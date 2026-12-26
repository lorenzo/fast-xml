module Main (main) where

import Control.Exception (try)
import Data.ByteString qualified as B
import Data.Conduit
import Data.Conduit.List qualified as CL
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast (Element (..), defaultParseOptions)
import Text.XML.Fast.Conduit
import Text.XML.Fast.Stream (endOfInput, feed)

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
            "fast-xml-conduit"
            [ testCase "events are those of the incremental parser" $ do
                evs <- runConduit (CL.sourceList (chunks 7 doc) .| events .| CL.consume)
                let (direct, Right p) = feed (newParser defaultParseOptions) doc
                    (rest, Nothing) = endOfInput p
                evs @?= direct ++ rest
            , testCase "events of chunks longer than the pieces they are parsed in" $ do
                let long = "<r>" <> B.concat (replicate 5000 "<item n='1'>x &amp; \xC3\xA9</item>\n") <> "</r>"
                    (direct, Right p) = feed (newParser defaultParseOptions) long
                    (rest, Nothing) = endOfInput p
                evs <- runConduit (CL.sourceList (chunks 50001 long) .| events .| CL.consume)
                assertBool "events differ" (evs == direct ++ rest)
            , testCase "elements" $ do
                es <- runConduit (CL.sourceList (chunks 13 doc) .| elements (\d _ -> d == 1) .| CL.consume)
                length es @?= 300
                map elementName es @?= replicate 300 "item"
            , testCase "an error is thrown after the events before it" $ do
                r <- try (runConduit (CL.sourceList (chunks 5 "<a><b/></c>") .| events .| CL.consume))
                case r of
                    Left e -> errorMessage e @?= "mismatched end tag: expected </a>, found </c>"
                    Right evs -> assertFailure ("accepted: " ++ show evs)
            , testCase "events reach the pipeline before the end is checked" $ do
                got <- runConduit (CL.sourceList ["<a><b/>"] .| events .| CL.take 3)
                length got @?= 3
            ]
