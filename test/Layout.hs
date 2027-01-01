-- GHC 9.14.1 on ARM stops at this module otherwise: "check_off: -1 is out of 12 bit"
{-# OPTIONS_GHC -O0 #-}

{- | The array of the compact DOM, which @fast-html@ makes too. If a test here
fails, the layout has changed: that takes a major release, and a new version of
@fast-html@.
-}
module Layout (layoutTests) where

import Data.ByteString qualified as B
import Data.Map.Strict qualified as M
import Data.Primitive.PrimArray (primArrayFromList, primArrayToList)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.Internal.Compact
import Text.XML.Fast.Types (Attribute (..), Element (..), Instruction (..), Prolog (..))
import Text.XML.Fast.Types qualified as X

layoutTests :: TestTree
layoutTests =
    testGroup
        "layout of the compact DOM"
        [ testCase "elements, attributes and text" $
            nodes "<a b='c'><d/>ef</a>"
                @?= Right [0, 1, 1, 1, 17, 3, 1, 6, 1, 0, 10, 1, 0, 14, 1, 13, 2]
        , testCase "other nodes" $
            nodes "<a><!--b--><?c d?><![CDATA[e]]>&lt;</a>"
                @?= Right [0, 1, 1, 0, 19, 3, 7, 1, 4, 13, 1, 15, 1, 2, 27, 1, 5, 31, 4]
        , testCase "strings that are not in the input" $
            case C.parse "<a b='&lt;'/>" of
                Left e -> assertFailure (show e)
                Right d -> do
                    primArrayToList (cdNodes d) @?= [0, 1, 1, 1, 9, 3, 1, -1, 1]
                    cdSide d @?= "<"
        , testCase "a tree made by hand" $
            C.toElement (C.root (Document "ab" "xyz" (primArrayFromList [0, 0, 1, 1, 25, 1, 1, -2, 2, 0, 1, 1, 0, 14, 1, -1, 3, 3, 0, 2, 4, 0, 1, 1, 1]) none [] M.empty))
                @?= Element "a" [Attribute "b" "yz"] [X.NodeElement (Element "b" [] []), X.NodeText "xyz", X.NodeComment "ab", X.NodeInstruction (Instruction "a" "b")]
        ]
  where
    none = Prolog Nothing [] Nothing []
    nodes :: B.ByteString -> Either String [Int]
    nodes = either (Left . show) (Right . primArrayToList . cdNodes) . C.parse
