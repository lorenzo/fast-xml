-- | The options that change the tree from what the standard says.
module Options (optionTests) where

import Control.Exception (evaluate)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Foldable (for_)
import Data.List (sort)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Text.HTML.Fast
import Text.HTML.Fast.Compact qualified as C
import Text.HTML.Fast.Tokenizer (preprocess)
import Text.XML.Fast.Render (renderElement)
import Text.XML.Fast.XHTML (renderHtmlElement)
import Properties (oneMegabyteOf)
import TreeProperties (TagSoup (..), Page (..), contexts, properNode, stress, textApart)

omitting, xhtml :: ParseOptions
omitting = defaultParseOptions{optOmitImplied = True}
xhtml = defaultParseOptions{optXhtml = True}

optionTests :: TestTree
optionTests =
    adjustOption (max (QuickCheckTests 10_000)) . testGroup "options" $
        [ testGroup "optOmitImplied" $
            [ testCase (show page) (written omitting page @?= tree)
            | (page, tree) <-
                [ ("", "<html></html>")
                , ("x", "<html>x</html>")
                , ("<title>t</title> <p>x", "<html><title>t</title> <p>x</p></html>")
                , ("<head><title>t</title><body class=c>x", "<html><head><title>t</title></head><body class=\"c\">x</body></html>")
                , ("x<body class=c>y", "<html><body class=\"c\">xy</body></html>")
                , ("<table><tr><th>H</th></tr><tr><td>1</td></tr></table>", "<html><table><tr><th>H</th></tr><tr><td>1</td></tr></table></html>")
                , ("<table><tbody><tr><th>H</table>", "<html><table><tbody><tr><th>H</th></tr></tbody></table></html>")
                , ("<table><thead><tr><th>H</thead><tr><td>1</table>", "<html><table><thead><tr><th>H</th></tr></thead><tr><td>1</td></tr></table></html>")
                , ("<table> <tr> <td>1</table>", "<html><table> <tr> <td>1</td></tr></table></html>")
                , ("<table><td>1<tbody><td>2</table>", "<html><table><td>1</td><tbody><td>2</td></tbody></table></html>")
                , ("<table><col><tr><td>1</table>", "<html><table><col/><tr><td>1</td></tr></table></html>")
                , ("<table>a<tr>b<td>1</table>c", "<html>ab<table><tr><td>1</td></tr></table>c</html>")
                , ("<b>x<p>y</b>z", "<html><b>x</b><p><b>y</b>z</p></html>")
                , ("a</p>b", "<html>a<p></p>b</html>")
                , ("<frameset><frame>", "<html><frameset><frame/></frameset></html>")
                ]
            ]
                ++ [ testCase "fragments" do
                        map render (parseFragmentWith omitting (InHtml "table") "<tr><td>1") @?= ["<tr><td>1</td></tr>"]
                        map render (parseFragment (InHtml "table") "<tr><td>1") @?= ["<tbody><tr><td>1</td></tr></tbody>"]
                   , testProperty "nothing else changes" \(TagSoup s) ->
                        let full = parse s
                            less = parseWith omitting s
                            other = sort . filter (`notElem` ["head", "body", "colgroup", "tbody", "tr"]) . map elementName . descendants . docRoot
                         in counterexample (show less) $
                                conjoin [textContent (docRoot less) === textContent (docRoot full), other less === other full, property (properNode (NodeElement (docRoot less)))]
                   , sameCompact omitting
                   ]
        , testGroup "optXhtml" $
            [ testCase (show page) (written xhtml page @?= "<html><head></head><body>" <> body <> "</body></html>")
            | (page, body) <-
                [ ("<p><a id='p1'/>one</p>", "<p><a id=\"p1\"></a>one</p>")
                , ("<div/><p/>x", "<div></div><p></p>x")
                , ("<b/>x<i>y<i/>z</i>", "<b></b>x<i>y<i></i>z</i>")
                , ("a<script src='a.js'/>b<style/>c<textarea/>\nd", "a<script src=\"a.js\"></script>b<style></style>c<textarea></textarea>\nd")
                , ("<plaintext/><p>x", "<pre></pre><p>x</p>")
                , ("<pre/>\nx", "<pre></pre>\nx")
                , ("<table><tr><td/><td>x</td></tr><tr/></table>y", "<table><tbody><tr><td></td><td>x</td></tr><tr></tr></tbody></table>y")
                , ("<table><div/><tr><td>x</table>", "<div></div><table><tbody><tr><td>x</td></tr></tbody></table>")
                , ("<form>a<form/>b<input></form>", "<form>ab<input/></form>")
                , ("<select><option/><option>x</select>", "<select><option></option><option>x</option></select>")
                , ("<svg><path/><g/></svg>x", "<svg><path/><g/></svg>x")
                , ("<p>a<![CDATA[<b> & ]]>c", "<p>a&lt;b&gt; &amp; c</p>")
                ]
            ]
                ++ [ testCase "elements that are never open" (written xhtml "a<br/>b<hr/>c<img/>" @?= written defaultParseOptions "a<br>b<hr>c<img>")
                   , testCase "a title does not swallow the page" $
                        written xhtml "<html><head><title/><link href='a'/></head><body><p>x</p></body></html>"
                            @?= "<html><head><title></title><link href=\"a\"/></head><body><p>x</p></body></html>"
                   , testCase "by default it does" $
                        written defaultParseOptions "<title/><p>x" @?= "<html><head><title>&lt;p&gt;x</title></head><body></body></html>"
                   , testProperty "no change without a self-closing tag" \(TagSoup s) ->
                        not ("/>" `B.isInfixOf` s) ==> parseWith xhtml s === parse s
                   , testProperty "a page that is written as XML reads the same" \(Page page) ->
                        let e = asInXml page
                            xml = renderElement e
                         in counterexample (show xml) $
                                conjoin [docRoot (parseWith xhtml xml) === e, docRoot (parseWith both xml) === e]
                   , testProperty "a proper tree" \(TagSoup s) -> let d = parseWith xhtml (selfClose s) in counterexample (show d) (properNode (NodeElement (docRoot d)))
                   , testProperty "proper fragments" \(TagSoup s) ->
                        forAll (elements contexts) \c -> let ns = parseFragmentWith both c (selfClose s) in counterexample (show ns) (all properNode ns && textApart ns)
                   , sameCompact xhtml
                   ]
        , testGroup
            "optMaxCopied"
            [ testCase "none" do
                written (limited 0) "<p><b>x<p>y" @?= "<html><head></head><body><p><b>x</b></p><p>y</p></body></html>"
                written (limited 0) "<b>x<p>y</b>z" @?= "<html><head></head><body><b>x<p>y</p></b>z</body></html>"
            , testCase "some" $
                written (limited 1) "<p><b>x<p>y<p>z" @?= "<html><head></head><body><p><b>x</b></p><p><b>y</b></p><p>z</p></body></html>"
            , testCase "attributes count" $
                written (limited 2) "<p><b a b c>x<p>y<p>z" @?= written (limited 4) "<p><b a b c>x<p>y<p>z"
            , testCase "a page made to be huge stays small" $
                for_ [manyTags, manyAttributes, misnested] \page -> do
                    let n = B.length page
                        size = weight (docRoot (parseWith (limited n) page))
                    assertBool (show (n, size)) (size <= 4 * n)
            , testProperty "a high one changes nothing" \(TagSoup s) -> parseWith (limited maxBound) s === parse s
            , testProperty "nor does the size of the page, for this soup" \(TagSoup s) ->
                let s' = s <> B.replicate 2000 0x20 in parseWith (limited (B.length s')) s' === parse s'
            , testProperty "no text is lost" \(TagSoup s) (NonNegative n) ->
                let letters = B.sort . B.filter (> 0x20) . textContent . docRoot
                    d = parseWith (limited n) s
                 in counterexample (show d) (letters d === letters (parse s) .&&. properNode (NodeElement (docRoot d)))
            , sameCompact (limited 3)
            ]
        , testGroup
            "offsets"
            [ testCase "where the tags are" $
                offsets defaultParseOptions " <p>a<b>c<p>d<table><tr><td>e</table><image>"
                    @?= [("html", Nothing), ("head", Nothing), ("body", Nothing), ("p", Just 1), ("b", Just 5), ("p", Just 9), ("b", Just 5), ("table", Just 13), ("tbody", Nothing), ("tr", Just 20), ("td", Just 24), ("img", Just 37)]
            , testCase "of html, head and body" $
                offsets defaultParseOptions "<!doctype html><html><head></head><body>" @?= [("html", Just 15), ("head", Just 21), ("body", Just 34)]
            , testCase "of a body that comes late" $
                offsets defaultParseOptions "x<body a><html b><body c>" @?= [("html", Just 9), ("head", Nothing), ("body", Just 1)]
            , testCase "not of text" do
                let (d, at) = C.parseWithOffsets defaultParseOptions "<p>x"
                [C.tagOffset at n | p <- C.descendantsNamed "p" (C.root d), n <- C.children p] @?= [Nothing]
            , testProperty "the tag is there" \(TagSoup s) ->
                forAll (elements [defaultParseOptions, both, omitting, limited 3]) \opts ->
                    let s' = selfClose s
                        input = preprocess s'
                        right (name, at) = case at of
                            Just i -> BC.map toLower (B.take (B.length name + 1) (B.drop i input)) `elem` ["<" <> BC.map toLower name, "<ima" ]
                            Nothing -> name `elem` ["html", "head", "body", "colgroup", "tbody", "tr", "p", "br"]
                     in conjoin [counterexample (show x) (right x) | x <- offsets opts s']
            , testProperty "the tree is the same" \(TagSoup s) ->
                C.toDocument (fst (C.parseWithOffsets both s)) === parseWith both s
            ]
        , sameCompact both
        , testGroup
            "a megabyte of one thing is no trouble"
            [ testCase (show x) (() <$ evaluate (C.parseWith both (oneMegabyteOf x)))
            | x <- stress ++ ["<a/>", "<b/>", "<p/>", "<div/>x", "<title/>", "<table/>", "<tr/>", "<table><tr/>", "<form/>", "<![CDATA[x]]>"]
            ]
        ]
  where
    limited n = defaultParseOptions{optMaxCopied = Just n}
    offsets opts s = let (d, at) = C.parseWithOffsets opts s in [(C.name n, C.tagOffset at n) | n <- C.root d : C.descendants (C.root d)]
    numbered n f = B.concat [f (BC.pack (show i)) | i <- [1 .. n :: Int]]
    manyTags = "<p>" <> numbered 600 (\i -> "<b id=" <> i <> ">") <> B.concat (replicate 6000 "<p>x")
    manyAttributes = "<p><b" <> numbered 3000 (\i -> " a" <> i) <> ">" <> B.concat (replicate 6000 "<p>x")
    misnested = "<b" <> numbered 3000 (\i -> " a" <> i) <> ">" <> B.concat (replicate 6000 "<p></b>")
    weight e = sum [1 + length as | Element _ as _ <- descendants e]
    both = xhtml{optOmitImplied = True, optScripting = True}
    written opts = renderHtmlElement . docRoot . parseWith opts
    render = \case NodeElement e -> renderHtmlElement e; n -> BC.pack (show n)

{- | Without what HTML reads differently from XML: text in scripts and styles, and
a line end at the start of some elements.
-}
asInXml :: Element -> Element
asInXml (Element n as kids)
    | n `elem` ["script", "style"] = Element n as []
    | n `elem` ["pre", "textarea"], NodeText t : rest <- kids = Element n as (NodeText ("x" <> t) : map node rest)
    | otherwise = Element n as (map node kids)
  where
    node = \case NodeElement e -> NodeElement (asInXml e); other -> other

sameCompact :: ParseOptions -> TestTree
sameCompact opts = testProperty "the compact tree is the same" \(TagSoup s) ->
    let s' = selfClose s in C.toDocument (C.parseWith opts s') === parseWith opts s'

-- | With a slash in every other tag.
selfClose :: B.ByteString -> B.ByteString
selfClose s = B.concat (zipWith (\part end -> part <> end) (BC.split '>' s) (cycle [">", "/>"]))
