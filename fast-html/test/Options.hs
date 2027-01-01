-- | The options that change the tree from what the standard says.
module Options (optionTests) where

import Control.Exception (evaluate)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.List (sort)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Text.HTML.Fast
import Text.HTML.Fast.Compact qualified as C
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
        , sameCompact both
        , testGroup
            "a megabyte of one thing is no trouble"
            [ testCase (show x) (() <$ evaluate (C.parseWith both (oneMegabyteOf x)))
            | x <- stress ++ ["<a/>", "<b/>", "<p/>", "<div/>x", "<title/>", "<table/>", "<tr/>", "<table><tr/>", "<form/>", "<![CDATA[x]]>"]
            ]
        ]
  where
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
