-- | "Text.XML.Fast.XHTML": the HTML entities, and rendering as HTML.
module XHTML (xhtmlTests) where

import Data.ByteString qualified as B
import Data.Map.Strict qualified as M
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.XHTML

-- | The root element, parsed with the HTML entities and rendered as HTML.
html :: B.ByteString -> B.ByteString
html = either (error . renderError) (renderHtmlElement . docRoot) . parseWith xhtmlParseOptions

(==>) :: B.ByteString -> B.ByteString -> Assertion
doc ==> expected = html doc @?= expected

-- | Rendered as it was written.
same :: B.ByteString -> Assertion
same doc = doc ==> doc

strict :: B.ByteString
strict = "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Strict//EN\" \"http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd\">"

xhtmlTests :: TestTree
xhtmlTests =
    testGroup
        "XHTML"
        [ testGroup
            "entities"
            [ testCase "the table is complete and in order" $ do
                M.valid htmlEntities @?= True
                M.size htmlEntities @?= 2125
                [n | n <- M.keys htmlEntities, M.notMember n htmlEntities] @?= []
            , testCase "first, last, and texts of one and two characters" $ do
                M.lookup "AElig" htmlEntities @?= Just (entityText "\xC6")
                M.lookup "zwnj" htmlEntities @?= Just (entityText "\x200C")
                M.lookup "nbsp" htmlEntities @?= Just (entityText "\xA0")
                M.lookup "Afr" htmlEntities @?= Just (entityText "\x1D504")
                M.lookup "acE" htmlEntities @?= Just (entityText "\x223E\x333")
            , testCase "with and without an XHTML doctype, in both trees" $ do
                let texts doc =
                        ( textContent . docRoot <$> parseWith xhtmlParseOptions doc
                        , C.textContent . C.root <$> C.parseWith xhtmlParseOptions doc
                        )
                    expected = Right "a\xC2\xA0\&b\xE2\x80\xA6"
                mapM_
                    (\dt -> texts (dt <> "<p>a&nbsp;b&hellip;</p>") @?= (expected, expected))
                    ["", "<!DOCTYPE html>", strict]
            ]
        , testGroup
            "rendering"
            [ testCase "empty elements have end tags, void elements do not" $ do
                "<div><script src='a.js'/><p/><br></br><img alt=''/></div>"
                    ==> "<div><script src=\"a.js\"></script><p></p><br/><img alt=\"\"/></div>"
                "<P><BR/><SPAN/></P>" ==> "<P><BR/><SPAN></SPAN></P>"
                "<p><br> x </br></p>" ==> "<p><br/></p>"
            , testCase "text and attribute values are escaped" $
                "<p title='&quot;&lt;&amp;'>&lt;a&gt; &amp;<![CDATA[<b>&]]></p>"
                    ==> "<p title=\"&quot;&lt;&amp;\">&lt;a&gt; &amp;&lt;b&gt;&amp;</p>"
            , testCase "scripts and styles are not escaped" $ do
                "<script>if (a &lt; b &amp;&amp; i&lt;scripts.length) x()</script>"
                    ==> "<script>if (a < b && i<scripts.length) x()</script>"
                "<script>//<![CDATA[\na < b\n//]]></script>" ==> "<script>//\na < b\n//</script>"
                "<style>a &gt; b { }</style>" ==> "<style>a > b { }</style>"
            , testCase "nothing in a script or style ends it early" $ do
                "<script>x = '&lt;/SCRIPT&gt;'; y = '&lt;!--&lt;script&gt;'</script>"
                    ==> "<script>x = '\\u003C/SCRIPT>'; y = '<!--\\u003Cscript>'</script>"
                "<script>&lt;&lt;/script </script>" ==> "<script><\\u003C/script </script>"
                "<style>a { content: '&lt;/style&gt;' }</style>"
                    ==> "<style>a { content: '\\3C /style>' }</style>"
            , testCase "a backslash before the tag is not escaped itself" $ do
                "<script>'\\&lt;/script&gt;'</script>" ==> "<script>'\\u003C/script>'</script>"
                "<script>'\\\\&lt;/script&gt;'</script>" ==> "<script>'\\\\\\u003C/script>'</script>"
            , testCase "code that only looks like a tag is left alone" $ do
                "<script>n&lt;/scripts/.test(s); i&lt;script</script>" ==> "<script>n</scripts/.test(s); i<script</script>"
                "<script>'&lt;script&gt;'</script>" ==> "<script>'<script>'</script>"
                "<script><![CDATA[<!--\nx()\n//-->]]></script>" ==> "<script><!--\nx()\n//--></script>"
            , testCase "nothing in a noscript ends it early" $ do
                "<noscript><p>a<!--</noscript><script>x</script>-->&lt;/noscript&gt;</p></noscript>"
                    ==> "<noscript><p>a&lt;/noscript&gt;</p></noscript>"
                "<noscript><style>'&lt;/noscript&gt;'</style></noscript>"
                    ==> "<noscript><style>'\\3C /noscript>'</style></noscript>"
                "<style>'&lt;/noscript&gt;'</style>" ==> "<style>'</noscript>'</style>"
            , testCase "elements that HTML reads as text" $ do
                "<iframe src='a'>b<!--</iframe><script>x</script>--></iframe>" ==> "<iframe src=\"a\"></iframe>"
                "<noframes><p/></noframes>" ==> "<noframes></noframes>"
                "<div><xmp>\na &lt; b</xmp><plaintext>c</plaintext></div>"
                    ==> "<div><pre>\n\na &lt; b</pre><pre>c</pre></div>"
            , testCase "comments in elements with only text are left out" $ do
                "<script>a<!-- b -->c</script>" ==> "<script>ac</script>"
                "<title>a<!-- </title><script>x</script> -->&lt;</title>" ==> "<title>a&lt;</title>"
            , testCase "comments cannot end early" $ do
                same "<p><!-- a > b --></p>"
                "<p><!-->x--></p>" ==> "<p><!-- >x--></p>"
                "<p><!--->x--></p>" ==> "<p><!-- ->x--></p>"
            , testCase "processing instructions are left out" $
                "<p>a<?x y > z?>b</p>" ==> "<p>ab</p>"
            , testCase "a line end at the start of pre and textarea is kept" $ do
                "<pre>\na</pre>" ==> "<pre>\n\na</pre>"
                "<pre><?x?><![CDATA[\na]]></pre>" ==> "<pre>\n\na</pre>"
                "<textarea>\n</textarea>" ==> "<textarea>\n\n</textarea>"
                same "<pre>a\n</pre>"
                same "<pre><b>\na</b></pre>"
                same "<pre><!--x-->\na</pre>"
                "<noscript><pre><!--x-->\na</pre></noscript>" ==> "<noscript><pre>\n\na</pre></noscript>"
            , testCase "svg and math follow the rules for foreign content" $ do
                same "<svg><path d=\"M0 0\"/><style>a &gt; b</style><title>x<br/></title></svg>"
                same "<svg/>"
                "<svg><foreignObject><div/><script>a &lt; b</script></foreignObject><g/></svg>"
                    ==> "<svg><foreignObject><div></div><script>a < b</script></foreignObject><g/></svg>"
                "<math><annotation-xml encoding='text/html'><p/></annotation-xml><annotation-xml><mi/><svg><desc><p/></desc></svg></annotation-xml></math>"
                    ==> "<math><annotation-xml encoding=\"text/html\"><p></p></annotation-xml><annotation-xml><mi/><svg><desc><p></p></desc></svg></annotation-xml></math>"
            , testCase "documents get the HTML doctype and lose the XML declaration" $ do
                let doc = "<?xml version='1.0'?><!--a--><?p i?>" <> strict <> "<html/><!--b-->"
                (renderHtml <$> parse doc) @?= Right "<!DOCTYPE html>\n<!--a--><html></html><!--b-->"
            ]
        ]
