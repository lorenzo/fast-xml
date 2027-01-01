{- | Parsing, rendering and tokenizing pages, against zenacy-html, which
builds the same tree, and tagsoup, which makes tokens. With file names in @BENCH_HTML@,
separated by spaces, those pages too.
-}
module Main (main) where

import Data.ByteString qualified as B
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Environment (lookupEnv)
import Test.Tasty.Bench
import Text.HTML.TagSoup qualified as TS
import Zenacy.HTML qualified as Z

import Text.HTML.Fast (docRoot, parse, textContent)
import Text.HTML.Fast.Compact qualified as C
import Text.HTML.Fast.Tokenizer (tokenize)
import Text.XML.Fast.XHTML (renderHtml)

main :: IO ()
main = do
    files <- maybe [] words <$> lookupEnv "BENCH_HTML"
    pages <- mapM B.readFile files
    defaultMain (map (uncurry page) ([("markup", markup), ("prose", prose)] ++ zip files pages))

page :: String -> B.ByteString -> Benchmark
page name s =
    bgroup
        (name ++ ", " ++ show (B.length s `div` 1000) ++ " KB")
        [ bench "fast-html, tree" (nf parse s)
        , bench "fast-html, compact tree" (whnf C.parse s)
        , bench "fast-html, tree, read" (whnf (B.length . textContent . docRoot . parse) s)
        , bench "fast-html, compact tree, read" (whnf (B.length . C.textContent . C.root . C.parse) s)
        , env (pure (parse s)) (bench "renderHtml" . whnf (B.length . renderHtml))
        , bench "fast-html, tokens" (nf tokenize s)
        , bench "zenacy-html, tree" (whnf (size . Z.htmlParseEasy . TE.decodeUtf8Lenient) s)
        , bench "tagsoup, fast options" (whnf (total . TS.parseTagsOptions TS.parseOptionsFast) s)
        , bench "tagsoup" (whnf (total . TS.parseTags) s)
        ]

-- | Look at every string, as tagsoup's tags have no 'NFData' instance.
total :: [TS.Tag B.ByteString] -> Int
total = sum . map \case
    TS.TagOpen n as -> B.length n + sum [B.length a + B.length v | (a, v) <- as]
    TS.TagClose n -> B.length n
    TS.TagText t -> B.length t
    TS.TagComment t -> B.length t
    _ -> 0

-- | Look at every string, for the same reason.
size :: Z.HTMLNode -> Int
size = \case
    Z.HTMLDocument _ _ ns -> sum (map size ns)
    Z.HTMLFragment _ ns -> sum (map size ns)
    Z.HTMLElement n _ as ns -> T.length n + sum [T.length (Z.htmlAttrName a) + T.length (Z.htmlAttrVal a) | a <- as] + sum (map size ns)
    Z.HTMLTemplate _ _ n -> size n
    Z.HTMLText t -> T.length t
    Z.HTMLComment t -> T.length t
    _ -> 0

markup, prose :: B.ByteString
markup = "<table>" <> B.concat (replicate 4000 "<tr class=\"row odd\"><td id=c1><a href=\"/item?id=1&amp;p=2\" title='An item'>Item</a></td><td>12.50<br></td></tr>\n")
prose = B.concat (replicate 2000 "<p>It was the best of times, it was the worst of times, it was the age of wisdom&mdash;it was the age of <em>foolishness</em>, it was the epoch of belief, it was the epoch of incredulity.</p>\n")
