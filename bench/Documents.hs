-- | The documents that both benchmarks parse.
module Documents (records, prose, deep) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC

{- | A record-oriented document like a data feed: many small elements with
attributes and short text.
-}
records :: Int -> B.ByteString
records n =
    B.concat $
        ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<catalog xmlns=\"urn:example:catalog\">\n"]
            ++ [ B.concat
                    [ "  <book id=\"bk"
                    , i
                    , "\" lang=\"en\" available=\"true\">\n"
                    , "    <author>Author Name "
                    , i
                    , "</author>\n"
                    , "    <title>A fairly ordinary book title, volume "
                    , i
                    , "</title>\n"
                    , "    <genre>Computer</genre>\n"
                    , "    <price currency=\"EUR\">44.95</price>\n"
                    , "    <publish_date>2000-10-01</publish_date>\n"
                    , "    <description>An in-depth look at creating applications with XML. "
                    , "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor.</description>\n"
                    , "  </book>\n"
                    ]
               | k <- [1 .. n]
               , let i = BC.pack (show k)
               ]
            ++ ["</catalog>\n"]

-- | Text-heavy markup with entity and character references, comments and CDATA.
prose :: Int -> B.ByteString
prose n =
    B.concat $
        ["<article>\n"]
            ++ replicate
                n
                ( B.concat
                    [ "<p class=\"body\">The quick brown fox &amp; the lazy dog &#8212; a &lt;classic&gt; pangram. "
                    , "Sphinx of black quartz, judge my vow. <em>Pack my box</em> with five dozen liquor jugs.</p>\n"
                    , "<!-- a comment -->\n<pre><![CDATA[if (a < b && c > d) { return; }]]></pre>\n"
                    ]
                )
            ++ ["</article>\n"]

-- | Deeply nested elements.
deep :: Int -> B.ByteString
deep n = B.concat (replicate n "<d a='1'>") <> "x" <> B.concat (replicate n "</d>")
