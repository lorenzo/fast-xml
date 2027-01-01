module Main (main) where

import Test.Tasty

import Html5lib (html5libTests)
import Properties (propertyTests)
import TreeConstruction (treeConstructionTests)
import TreeProperties (treePropertyTests)

main :: IO ()
main = do
    tokenizer <- html5libTests
    trees <- treeConstructionTests
    defaultMain (localOption (mkTimeout 10_000_000) (testGroup "fast-html" [tokenizer, propertyTests, trees, treePropertyTests]))
