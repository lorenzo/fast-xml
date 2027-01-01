-- | The names of SVG and MathML, on tokens as its documentation does it.
module Foreign (foreignTests) where

import Data.ByteString qualified as B
import Test.Tasty
import Test.Tasty.HUnit

import Text.HTML.Fast qualified as H
import Text.HTML.Fast.Foreign
import Text.HTML.Fast.Tokenizer

foreignTests :: TestTree
foreignTests =
    testGroup
        "names of SVG and MathML"
        [ testCase "on tokens, as in the tree" do
            let page = "<p viewbox=1><svg viewBox='0 0 1 1'><LINEARGRADIENT gradientunits=x></linearGradient><foreignobject><p refx=2></p></foreignObject></svg><math definitionurl=u></math>"
            [n : map attrName as | StartTag n as _ <- foreignNames (tokenize page)]
                @?= [ ["p", "viewbox"]
                    , ["svg", "viewBox"]
                    , ["linearGradient", "gradientUnits"]
                    , ["foreignObject"]
                    , ["p", "refX"]
                    , ["math", "definitionURL"]
                    ]
            [n | EndTag n <- foreignNames (tokenize page)] @?= ["linearGradient", "p", "foreignObject", "svg", "math"]
        , testCase "outside of SVG, after it, and in one in another" do
            let names s = [n | StartTag n _ _ <- foreignNames (tokenize s)]
            names "<clippath><svg/><clippath><svg></svg><clippath>" @?= ["clippath", "svg", "clippath", "svg", "clippath"]
            names "<svg><foreignobject><svg></svg></foreignobject><clippath>" @?= ["svg", "foreignObject", "svg", "clipPath"]
        , testCase "the tree has the same ones" do
            let page = "<svg viewbox=1><clippath></clippath><fegaussianblur stddeviation=1></fegaussianblur></svg>" :: B.ByteString
            [H.elementName e : map H.attrName (H.elementAttrs e) | svg <- H.descendantsNamed "svg" (H.docRoot (H.parse page)), e <- svg : H.descendants svg]
                @?= [n : map attrName as | StartTag n as _ <- foreignNames (tokenize page)]
        ]

foreignNames :: [Token] -> [Token]
foreignNames = go []
  where
    -- with the @svg@ and @math@ elements that are open, the innermost first
    go open (t : ts) = case t of
        StartTag n as closed
            | Just ns <- lookup n roots -> rename ns n as closed : go (if closed then open else ns : open) ts
            | ns : _ <- open -> rename ns n as closed : go open ts
        EndTag n
            | Just ns <- lookup n roots -> t : go (drop 1 (dropWhile (/= ns) open)) ts
            | ns : _ <- open -> EndTag (foreignName ns n) : go open ts
        _ -> t : go open ts
    go _ [] = []
    roots = [("svg", SVG), ("math", MathML)]
    rename ns n as = StartTag (foreignName ns n) [Attribute (foreignAttribute ns a) v | Attribute a v <- as]
