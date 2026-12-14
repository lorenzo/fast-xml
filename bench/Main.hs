module Main (main) where

import Control.DeepSeq (NFData (..))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Test.Tasty.Bench

import Text.XML qualified as Conduit
import Text.XML.Fast qualified as Fast
import Text.XML.Fast.Compact qualified as Compact
import Text.XML.Fast.SAX qualified as FastSAX
import Text.XML.Fast.Stream qualified as Stream
import Text.XML.Hexml qualified as Hexml
import Text.XML.Light qualified as Light
import Xeno.DOM qualified as XenoDOM
import Xeno.SAX qualified as XenoSAX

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

-- Orphan-free wrappers so results can be forced.
newtype Forced a = Forced a
instance NFData (Forced Hexml.Node) where
    -- hexml builds its tree in C; force by walking it
    rnf (Forced n) = walk n `seq` ()
      where
        walk x = sum (map walk (Hexml.children x)) + length (Hexml.attributes x) + 1 :: Int
instance NFData (Forced XenoDOM.Node) where
    rnf (Forced n) = walk n `seq` ()
      where
        walk x = sum (map walk (XenoDOM.children x)) + length (XenoDOM.attributes x) + 1 :: Int
instance NFData (Forced Compact.Document) where
    -- the array is built strictly; walk it like the xeno and hexml trees,
    -- whose children are elements only
    rnf (Forced d) = walk (Compact.root d) `seq` ()
      where
        walk x = sum (map walk (Compact.childElements x)) + length (Compact.attributes x) + 1 :: Int

-- | The same walk as 'Forced', written with the compact DOM's patterns.
newtype ViaPatterns = ViaPatterns Compact.Document

instance NFData ViaPatterns where
    rnf (ViaPatterns d) = walk (Compact.root d) `seq` ()
      where
        walk = \case
            Compact.Elem _ as es -> sum (map walk es) + length as + 1 :: Int
            _ -> 0
instance NFData (Forced Conduit.Document) where
    rnf (Forced d) = rnf d

main :: IO ()
main = do
    let small = records 10
        large = records 20000
        text = prose 20000
        nested = deep 5000
    mapM_
        (\(nm, b) -> putStrLn (nm ++ ": " ++ show (B.length b) ++ " bytes"))
        [("small", small), ("records", large), ("prose", text), ("deep", nested)]
    -- sanity: every parser must accept every input
    mapM_ (either (error . Fast.renderError) (const (pure ())) . Fast.parse) [small, large, text, nested]
    defaultMain
        [ suite "small (4 KB)" small True
        , suite "records (8.7 MB)" large True
        , suite "prose (5 MB, entities/CDATA)" text False
        , suite "deep (5000 levels)" nested False
        ]

{- | Read every name, attribute, text and processing-instruction string of
an already parsed compact document, with the accessors.
-}
readAccessors :: Compact.Node -> Int
readAccessors nd = case Compact.kind nd of
    Compact.ElementNode ->
        B.length (Compact.name nd)
            + attrBytes (Compact.attributes nd)
            + sum (map readAccessors (Compact.children nd))
    Compact.InstructionNode -> B.length (Compact.name nd) + B.length (Compact.text nd)
    _ -> B.length (Compact.text nd)

-- | 'readAccessors' with the patterns.
readPatterns :: Compact.Node -> Int
readPatterns = \case
    Compact.Element n as cs -> B.length n + attrBytes as + sum (map readPatterns cs)
    Compact.Text t -> B.length t
    Compact.CData t -> B.length t
    Compact.Comment t -> B.length t
    Compact.Instruction t c -> B.length t + B.length c

attrBytes :: [Fast.Attribute] -> Int
attrBytes as = sum [B.length (Fast.attrName a) + B.length (Fast.attrValue a) | a <- as]

suite :: String -> B.ByteString -> Bool -> Benchmark
suite name input withLight =
    bgroup name $
        [ bench "fast-xml DOM" $ nf Fast.parse input
        , bench "fast-xml compact DOM" $ nf (fmap Forced . Compact.parse) input
        , bench "fast-xml compact DOM (patterns)" $ nf (fmap ViaPatterns . Compact.parse) input
        , -- reading a document parsed once, outside the measurement
          bench "compact read only (accessors)" $ nf (readAccessors . Compact.root) parsedOnce
        , bench "compact read only (patterns)" $ nf (readPatterns . Compact.root) parsedOnce
        , bench "fast-xml compact DOM (no walk)" $ whnf (either (const False) (const True) . Compact.parse) input
        , bench "xeno DOM (no walk)" $ whnf (either (const False) (const True) . XenoDOM.parse) input
        , bench "fast-xml SAX (count elements)" $
            nf (FastSAX.fold FastSAX.defaultHandler{FastSAX.onStartElement = \n _ _ -> n + 1} (0 :: Int)) input
        , bench "fast-xml stream (count elements, 64 KB chunks)" $
            nf (Stream.foldLazy (Stream.newParser Fast.defaultParseOptions) countStart (0 :: Int)) chunked
        , bench "xeno DOM" $ nf (fmap Forced . XenoDOM.parse) input
        , bench "xeno SAX (validate)" $ nf XenoSAX.validate input
        , bench "hexml" $ nf (fmap Forced . Hexml.parse) input
        , bench "xml-conduit" $ nf (either (const Nothing) (Just . Forced) . Conduit.parseLBS Conduit.def . BL.fromStrict) input
        ]
            ++ [bench "xml (xml-light)" $ nf (fmap lightSize . Light.parseXMLDoc) input | withLight]
  where
    -- the input as it would arrive from a handle
    chunked = BL.fromChunks (chunks input)
    chunks b
        | B.null b = []
        | otherwise = B.copy (B.take 65536 b) : chunks (B.drop 65536 b)
    countStart n (Stream.EventStart _ _) = n + 1
    countStart n _ = n
    !parsedOnce = either (error . Fast.renderError) id (Compact.parse input)

-- | Force an xml-light tree completely.
lightSize :: Light.Element -> Int
lightSize e =
    length (Light.qName (Light.elName e))
        + sum [length (Light.attrVal a) | a <- Light.elAttribs e]
        + sum (map content (Light.elContent e))
  where
    content (Light.Elem c) = lightSize c
    content (Light.Text t) = length (Light.cdData t)
    content (Light.CRef r) = length r
