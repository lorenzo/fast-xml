{-# LANGUAGE TemplateHaskell #-}

-- The checked functions are exported so that GHC keeps them.

{- | Checks on the optimised Core of the parser's hot paths, made by the
inspection-testing plugin while this module compiles: a failed check
fails the build. They guard optimisations that the source does not show
and a refactor can quietly undo, which the benchmarks are too noisy to
catch reliably:

* the scanning primitives box nothing: no 'Int', 'Word' or 'Word8' values
  are built in their loops, which is why "Text.XML.Fast.Internal.Prim"
  keeps a single @OK#@ exit in each loop. (inspection-testing's own
  no-allocation check cannot be used: it counts the unboxed tuples and
  sums that flatparse returns results in as allocations.)
* the lexer's hot productions use no type class dictionaries, so that
  flatparse's monad and the byte tests are fully specialised.

The checks are made on monomorphic copies of the functions, at the types
the parser runs them at. Keep them to properties like these, not exact
Core: those break on compiler upgrades without anything getting slower.
-}
module Main (
    main,
    charDataScan,
    commentScan,
    piScan,
    cdataScan,
    attrScanDQ,
    attrScanSQ,
    nameScan,
    spaceScan,
    lexName,
    lexCharData,
    lexAttValue,
    lexReference,
    boxesAnInt,
    usesADictionary,
) where

import Data.ByteString qualified as B
import Data.List (sort)
import FlatParse.Stateful qualified as FP
import GHC.Exts (Int (I#), Word (W#))
import GHC.Word (Word64 (W64#), Word8 (W8#))
import Test.Inspection

import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Internal.Prim

-- | The parser's type, at the pure mode the DOM and SAX parsers run in.
type Parser = FP.Parser Env PErr

--------------------------------------------------------------------------------
-- Scanning primitives: no allocation

charDataScan, commentScan, piScan, cdataScan, attrScanDQ, attrScanSQ, nameScan, spaceScan :: Parser ()
charDataScan = skipCharData
commentScan = skipComment
piScan = skipPI
cdataScan = skipCData
attrScanDQ = skipAttr 0x22
attrScanSQ = skipAttr 0x27
nameScan = skipNameChars
spaceScan = skipSpaces

$( concat
    <$> sequence
        [ inspect (scanner `doesNotUse` box)
        | scanner <- ['charDataScan, 'commentScan, 'piScan, 'cdataScan, 'attrScanDQ, 'attrScanSQ, 'nameScan, 'spaceScan]
        , box <- ['I#, 'W#, 'W8#, 'W64#]
        ]
 )

{- | A parser that does box an 'Int': the check must fail on it, or it
would not be checking anything.
-}
boxesAnInt :: Parser Int
boxesAnInt = B.length <$> FP.byteStringOf skipSpaces

inspect $ ('boxesAnInt `doesNotUse` 'I#){expectFail = True}

--------------------------------------------------------------------------------
-- Lexer productions: no type class dictionaries

lexName, lexCharData, lexAttValue :: Parser B.ByteString
lexName = name
lexCharData = charData
lexAttValue = attValue

lexReference :: Parser Ref
lexReference = reference

inspect $ hasNoTypeClasses 'lexName
inspect $ hasNoTypeClasses 'lexCharData
inspect $ hasNoTypeClasses 'lexAttValue
inspect $ hasNoTypeClasses 'lexReference

{- | An overloaded parser, as a hot production would be if it lost its
specialisation: it takes an 'Ord' dictionary, so the check must fail on
it. (A concrete use of an overloaded function would not do: GHC
specialises it, and no dictionary is left.)
-}
usesADictionary :: (Ord a) => Parser a -> Parser [a]
usesADictionary p = sort <$> FP.many p

inspect $ (hasNoTypeClasses 'usesADictionary){expectFail = True}

main :: IO ()
main = putStrLn "inspection checks passed at compile time"
