module Main (main) where

import Test.Tasty

import Html5lib (html5libTests)
import Properties (propertyTests)

main :: IO ()
main = do
    html5lib <- html5libTests
    defaultMain (localOption (mkTimeout 10_000_000) (testGroup "fast-html" [html5lib, propertyTests]))
