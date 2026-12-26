module Main (main) where

import Control.Exception (try)
import Data.ByteString qualified as B
import Streamly.Data.Fold qualified as Fold
import Streamly.Data.Stream qualified as Stream
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast (Element (..), defaultParseOptions)
import Text.XML.Fast.Stream (endOfInput, feed)
import Text.XML.Fast.Streamly

doc :: B.ByteString
doc = "<?xml version='1.0'?><!DOCTYPE r [<!ENTITY e 'ent'>]><r>" <> B.concat (replicate 300 "<item n='1'>x &e; y</item>\n") <> "</r>"

chunks :: Int -> B.ByteString -> [B.ByteString]
chunks k b
    | B.null b = []
    | otherwise = B.take k b : chunks k (B.drop k b)

main :: IO ()
main =
    defaultMain $
        testGroup
            "fast-xml-streamly"
            [ testCase "events are those of the incremental parser" $ do
                evs <- Stream.toList (events (Stream.fromList (chunks 7 doc)))
                let (direct, Right p) = feed (newParser defaultParseOptions) doc
                    (rest, Nothing) = endOfInput p
                evs @?= direct ++ rest
            , testCase "events of chunks longer than the pieces they are parsed in" $ do
                let long = "<r>" <> B.concat (replicate 5000 "<item n='1'>x &amp; \xC3\xA9</item>\n") <> "</r>"
                    (direct, Right p) = feed (newParser defaultParseOptions) long
                    (rest, Nothing) = endOfInput p
                evs <- Stream.toList (events (Stream.fromList (chunks 50001 long)))
                assertBool "events differ" (evs == direct ++ rest)
            , testCase "elements" $ do
                es <- Stream.toList (elements (\d _ -> d == 1) (Stream.fromList (chunks 13 doc)))
                map elementName es @?= replicate 300 "item"
            , testCase "an error is thrown after the events before it" $ do
                r <- try (Stream.toList (events (Stream.fromList (chunks 5 "<a><b/></c>"))))
                case r of
                    Left e -> errorMessage e @?= "mismatched end tag: expected </a>, found </c>"
                    Right evs -> assertFailure ("accepted: " ++ show evs)
            , testCase "events go down the stream before the end is checked" $ do
                n <- Stream.fold Fold.length (Stream.take 3 (events (Stream.fromList ["<a><b/>"])))
                n @?= 3
            ]
