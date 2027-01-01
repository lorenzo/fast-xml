-- | What parsing and rendering allocate, and how many instructions they take, against a record.
module Main (main) where

import Data.ByteString qualified as B
import Lynceus

import Text.XML.Fast qualified as Fast
import Text.XML.Fast.Compact qualified as Compact
import Text.XML.Fast.SAX qualified as SAX

import Documents

main :: IO ()
main =
    defaultMain
        "bench/costs.record"
        [ group "tree" (each (nf Fast.parse))
        , group "compact" (each (whnf Compact.parse))
        , group "sax" (each (whnf (SAX.fold SAX.defaultHandler{SAX.onStartElement = \n _ _ -> n + 1} (0 :: Int))))
        , group "render" (each \s -> withSetup (pure (Fast.parse s)) (whnf (either (const 0) (B.length . Fast.render))))
        ]
  where
    each work = [bench name (withSetup (pure s) work) | (name, s) <- [("records", records 2000), ("prose", prose 2000), ("deep", deep 20000)]]
