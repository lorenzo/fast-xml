-- | What parsing and rendering allocate, and how many instructions they take, against a record.
module Main (main) where

import Data.ByteString qualified as B
import Lynceus

import Text.HTML.Fast (defaultParseOptions, parse)
import Text.HTML.Fast.Compact (ParseOptions (..))
import Text.HTML.Fast.Compact qualified as C
import Text.HTML.Fast.Tokenizer (tokenize)
import Text.XML.Fast.XHTML (renderHtml)

import Pages (malformed, markup, prose)

main :: IO ()
main =
    defaultMain
        "bench/costs.record"
        [ group "tree" (each (nf parse))
        , group "compact" (each (whnf C.parse))
        , group "options" (each \s -> whnf (fst . C.parseWithOffsets (options s)) s)
        , group "tokens" (each (nf tokenize))
        , group "render" (each \s -> withSetup (pure (parse s)) (whnf renderHtml))
        ]
  where
    each work = [bench name (withSetup (pure s) work) | (name, s) <- [("markup", markup), ("prose", prose), ("malformed", malformed)]]
    options s =
        defaultParseOptions
            { optScripting = True
            , optOmitImplied = True
            , optXhtml = True
            , optStrayCells = True
            , optMaxCopied = Just (B.length s)
            }
