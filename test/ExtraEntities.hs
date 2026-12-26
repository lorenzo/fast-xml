{- | 'optExtraEntities': replacement text for entities a document uses
without declaring them, in every front end.
-}
module ExtraEntities (extraEntityTests) where

import Data.ByteString qualified as B
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.SAX qualified as SAX
import Text.XML.Fast.Stream

opts :: ParseOptions
opts = defaultParseOptions{optExtraEntities = M.fromList [("nbsp", entityText "\xA0"), ("amp", entityText "WRONG"), ("ws", entityText "a\tb\nc"), ("lt2", entityText "<b>&x;")]}

-- | The text of the root element, from the DOM.
domText :: ParseOptions -> B.ByteString -> Either String B.ByteString
domText o = either (Left . errorMessage) (Right . textContent . docRoot) . parseWith o

-- | The same from the compact DOM, the SAX fold and the stream parser cut into 3-byte chunks.
otherTexts :: ParseOptions -> B.ByteString -> [Either String B.ByteString]
otherTexts o doc =
    [ either (Left . errorMessage) (Right . C.textContent . C.root) (C.parseWith o doc)
    , either (Left . errorMessage) (Right . B.concat . reverse) (SAX.foldWith o SAX.defaultHandler{SAX.onText = flip (:)} [] doc)
    , streamText o doc
    ]

streamText :: ParseOptions -> B.ByteString -> Either String B.ByteString
streamText o doc = go [] (newParser o) (chunks doc)
  where
    chunks b = if B.null b then [] else B.take 3 b : chunks (B.drop 3 b)
    texts = concatMap (\case EventText t -> [t]; _ -> [])
    go acc p [] = case endOfInput p of
        (evs, Nothing) -> Right (B.concat (reverse acc ++ texts evs))
        (_, Just e) -> Left (errorMessage e)
    go acc p (c : cs) = case feed p c of
        (evs, Right p') -> go (reverse (texts evs) ++ acc) p' cs
        (_, Left e) -> Left (errorMessage e)

-- | Every front end gives this text.
gives :: ParseOptions -> B.ByteString -> Either String B.ByteString -> Assertion
gives o doc expected = do
    domText o doc @?= expected
    mapM_ (@?= expected) (otherTexts o doc)

extraEntityTests :: TestTree
extraEntityTests =
    testGroup
        "extra entities (optExtraEntities)"
        [ testCase "an undeclared entity is taken from the table" $ do
            gives opts "<a>x&nbsp;y</a>" (Right "x\xC2\xA0y")
            gives opts "<a>&nbsp;</a>" (Right "\xC2\xA0")
            gives opts "<a>x&nbsp;y<b/>z\r\n&nbsp;</a>" (Right "x\xC2\xA0yz\n\xC2\xA0")
        , testCase "without it, the entity is undeclared" $
            gives defaultParseOptions "<a>x&nbsp;y</a>" (Left "undeclared entity 'nbsp'")
        , testCase "an entity the document declares takes precedence" $
            gives opts "<!DOCTYPE a [<!ENTITY nbsp 'N'>]><a>x&nbsp;y</a>" (Right "xNy")
        , testCase "the table also serves documents with a DTD" $
            gives opts "<!DOCTYPE a [<!ENTITY e 'E'>]><a>&e;&nbsp;</a>" (Right "E\xC2\xA0")
        , testCase "the predefined entities cannot be replaced" $
            gives opts "<a>&amp;</a>" (Right "&")
        , testCase "the text is not parsed for markup or references" $
            gives opts "<a>&lt2;</a>" (Right "<b>&x;")
        , testCase "in attribute values, with tabs and line ends as spaces" $ do
            let attrs o = fmap (elementAttrs . docRoot) . parseWith o
                cattrs o = fmap (C.attributes . C.root) . C.parseWith o
                doc = "<a t='x&nbsp;y' w='&ws;'/>"
                expected = [Attribute "t" "x\xC2\xA0y", Attribute "w" "a b c"]
            attrs opts doc @?= Right expected
            cattrs opts doc @?= Right expected
        , testCase "expansions count towards the limit" $ do
            let big = defaultParseOptions{optExtraEntities = M.singleton "e" (entityText (T.replicate 100 "x")), optEntityExpansionLimit = 250, optEntityExpansionRatio = 0}
            gives big "<a>&e;&e;</a>" (Right (B.replicate 200 0x78))
            gives big "<a>&e;&e;&e;</a>" (Left "entity expansion limit exceeded")
        , testCase "text from Text reads as UTF-8 bytes in every front end" $ do
            let o = defaultParseOptions{optExtraEntities = M.fromList [("e", entityText "\xE9\x20AC\x1D11E")]}
                utf8 = "\xC3\xA9\xE2\x82\xAC\xF0\x9D\x84\x9E"
            gives o "<a>x&e;y</a>" (Right ("x" <> utf8 <> "y"))
            fmap (C.textContentT . C.root) (C.parseWith o "<a>&e;</a>") @?= Right "\xE9\x20AC\x1D11E"
            entityTextUtf8 (entityText "\xE9\x20AC\x1D11E") @?= utf8
        , testCase "a half surrogate pair, which UTF-8 cannot hold, is replaced" $
            entityTextUtf8 (entityText (T.pack "\xD800")) @?= "\xEF\xBF\xBD"
        , testCase "shown as the call that makes it" $
            show (Just (entityText "a\xA0")) @?= "Just (entityText \"a\\160\")"
        ]
