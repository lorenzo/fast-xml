{-# OPTIONS_GHC -Wincomplete-patterns -Werror=incomplete-patterns #-}

{- | Tests of the compact DOM's pattern synonyms. The test suite turns off
incomplete-pattern warnings; this module turns them back on, as errors, so
that the total functions below fail to compile if the COMPLETE pragmas
stop covering every node.
-}
module Patterns (patternTests) where

import Control.Exception (evaluate)
import Data.ByteString qualified as B
import System.Mem (getAllocationCounter)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C

-- | Rebuild the ordinary DOM with 'C.Element'. Total without a wildcard.
viaElement :: C.Node -> Node
viaElement = \case
    C.Element n as cs -> NodeElement (Element n as (map viaElement cs))
    C.Text t -> NodeText t
    C.CData t -> NodeCData t
    C.Comment t -> NodeComment t
    C.Instruction t c -> NodeInstruction (Instruction t c)

-- | Every element, in document order, with 'C.Elem'. Total without a wildcard.
viaElem :: C.Node -> [C.Node]
viaElem nd = case nd of
    C.Elem _ _ es -> nd : concatMap viaElem es
    C.Text _ -> []
    C.CData _ -> []
    C.Comment _ -> []
    C.Instruction _ _ -> []

{- | Documents with every kind of node, text on both sides of an entity
with markup, and an empty processing instruction.
-}
fixtures :: [B.ByteString]
fixtures =
    [ "<a x='1' y='&amp;'>t&#233;<b/><!--c--><?p d?><![CDATA[x]]><b>u\r\n<c/></b>v</a>"
    , "<!DOCTYPE a [<!ENTITY e '<b k=\"v\"/>t<c/>'>]><a>x&e;&amp;<d/>&e;</a>"
    , "<!DOCTYPE a [<!ENTITY e 'x<b/>y'>]><a>&amp;&e;&#65;<?p?></a>"
    , "<a><b id='1'/><b id='2'/> <b id='3'><b id='4'/></b></a>"
    , "<a/>"
    ]

patternTests :: TestTree
patternTests =
    testGroup
        "compact DOM patterns"
        [ testCase "Element and the leaf patterns agree with toNode" $
            mapM_ (\doc -> let r = C.root (parsed doc) in viaElement r @?= C.toNode r) fixtures
        , testCase "Elem visits every element" $
            mapM_
                ( \doc -> do
                    let r = C.root (parsed doc)
                    map C.toNode (viaElem r) @?= map C.toNode (filter C.isElement (r : C.descendants r))
                )
                fixtures
        , testCase "childElements is children without the other nodes" $
            mapM_
                ( \doc -> do
                    let everywhere nd = nd : concatMap everywhere (C.children nd)
                    mapM_
                        ( \nd ->
                            map C.toNode (C.childElements nd) @?= map C.toNode (filter C.isElement (C.children nd))
                        )
                        (everywhere (C.root (parsed doc)))
                )
                fixtures
        , testCase "Element binds all children, Elem only the elements" $ do
            let r = C.root (parsed "<a> <b/><!--c--><?p d?><![CDATA[x]]></a>")
                elemsOnly = case r of C.Elem _ _ [C.Element "b" _ []] -> True; _ -> False
                oneChild = case r of C.Element _ _ [_] -> True; _ -> False
            assertBool "Elem _ _ [b]" elemsOnly
            assertBool "Element _ _ [_] must not match" (not oneChild)
        , testCase "text next to entities and an empty processing instruction" $ do
            let r = C.root (parsed "<!DOCTYPE a [<!ENTITY e 'x<b/>y'>]><a>&amp;&e;&#65;<?p?></a>")
            case C.children r of
                [C.Text t1, C.Element "b" [] [], C.Text t2, C.Instruction "p" c] -> do
                    t1 @?= "&x"
                    t2 @?= "yA"
                    c @?= ""
                other -> assertFailure ("unexpected children: " ++ show (map C.toNode other))
        , testCase "the patterns example in the module docs" $ do
            let prices :: C.Node -> [B.ByteString]
                prices (C.Elem "book" _ es) = [t | C.Element "price" _ [C.Text t] <- es]
                prices _ = []
                r = C.root (parsed "<shop><book>\n <title>A</title>\n <price>10</price>\n</book><book><price>2&#48;</price></book></shop>")
            concatMap prices (C.childElements r) @?= ["10", "20"]
        , testCase "matching Text does not decode the text" $ do
            -- deferred text: decoded when its bytes are demanded. Fields that
            -- lost their laziness (the package has StrictData on) would decode
            -- 100 KB here.
            let r = C.root (parsed ("<a>" <> B.concat (replicate 100000 "&amp;") <> "</a>"))
            [t] <- evaluate (C.children r)
            before <- getAllocationCounter
            matched <- evaluate (isText t)
            after <- getAllocationCounter
            assertBool "matched" matched
            assertBool ("allocated " ++ show (before - after) ++ " bytes") (before - after < 10000)
        ]

parsed :: B.ByteString -> C.Document
parsed doc = either (error . renderError) id (C.parse doc)

isText :: C.Node -> Bool
isText = \case
    C.Text _ -> True
    _ -> False
{-# NOINLINE isText #-}
