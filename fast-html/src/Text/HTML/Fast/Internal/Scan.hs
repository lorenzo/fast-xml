{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

{- | The loops over the input, on top of flatparse.

They are written with its internals, which is the fastest, and also avoids a
bug: GHC 9.14.1 can make code that crashes from a loop like these written with
the operations of 'ParserT' that returns something. (It takes the tag of the
unboxed sum in flatparse's result for a field. In the output of
@-ddump-stg-final@, a join point then converts its first argument with
@word2Int#@.)
-}
module Text.HTML.Fast.Internal.Scan (
    skipTo,
    skipToEither,
    skipWhile,
    skipNoting,
    isNext,
    isNextCI,

    -- * From fast-xml
    peekByte,
    peekByteAt,
    skipBytes,
) where

import Data.ByteString qualified as B
import Data.ByteString.Unsafe qualified as BU
import Data.Word (Word8)
import FlatParse.Stateful (ParserT (..), pattern OK#)
import GHC.Exts
import GHC.Word (Word64 (..), Word8 (..))

import Text.XML.Fast.Internal.Prim (firstFlagged, loadWord, peekByte, peekByteAt, skipBytes)

-- | Skip to this byte, or to the end of the input.
skipTo :: Word8 -> ParserT st r e ()
skipTo b = skipToEither b b
{-# INLINE skipTo #-}

{- | Skip to the first of either byte, or to the end of the input. Looks at
eight bytes at a time, as @skipWide@ in "Text.XML.Fast.Internal.Prim" does.
-}
skipToEither :: Word8 -> Word8 -> ParserT st r e ()
skipToEither (W8# b1) (W8# b2) = ParserT \_fp !_r eob s0 n st ->
    let !(W64# ones0) = 0x0101010101010101
        !(W64# highs0) = 0x8080808080808080
        bcast b = timesWord64# ones0 (wordToWord64# (word8ToWord# b))
        -- the constants are arguments, so that they stay in registers
        wide ones highs w1 w2 s = case 8# <=# minusAddr# eob s of
            1# ->
                let x = loadWord s
                    hasZero y = and64# (and64# (subWord64# y ones) (not64# y)) highs
                    hits = or64# (hasZero (xor64# x w1)) (hasZero (xor64# x w2))
                 in case eqWord64# hits (wordToWord64# 0##) of
                        1# -> wide ones highs w1 w2 (plusAddr# s 8#)
                        _ -> OK# st () (plusAddr# s (firstFlagged hits)) n
            _ -> narrow s
        narrow s = case eqAddr# s eob of
            1# -> OK# st () s n
            _ ->
                let b = indexWord8OffAddr# s 0#
                 in case orI# (eqWord8# b b1) (eqWord8# b b2) of
                        1# -> OK# st () s n
                        _ -> narrow (plusAddr# s 1#)
     in wide ones0 highs0 (bcast b1) (bcast b2) s0
{-# INLINE skipToEither #-}

-- | Skip the bytes that this is true of.
skipWhile :: (Word8 -> Bool) -> ParserT st r e ()
skipWhile p = ParserT \_fp !_r eob s0 n st ->
    let go s = case eqAddr# s eob of
            1# -> OK# st () s n
            _
                | p (W8# (indexWord8OffAddr# s 0#)) -> go (plusAddr# s 1#)
                | otherwise -> OK# st () s n
     in go s0
{-# INLINE skipWhile #-}

{- | Skip the bytes up to one that the first is true of. Whether the second is
true of any of them, so that they are not yet as they should be.
-}
skipNoting :: (Word8 -> Bool) -> (Word8 -> Bool) -> ParserT st r e Bool
skipNoting ends isOdd = ParserT \_fp !_r eob s0 n st ->
    let go s odd# = case eqAddr# s eob of
            1# -> OK# st (isTrue# odd#) s n
            _ ->
                let w = W8# (indexWord8OffAddr# s 0#)
                 in if ends w
                        then OK# st (isTrue# odd#) s n
                        else go (plusAddr# s 1#) (if isOdd w then 1# else odd#)
     in go s0 0#
{-# INLINE skipNoting #-}

-- | Whether the input goes on with these bytes, at this offset.
isNext :: Int -> B.ByteString -> ParserT st r e Bool
isNext = isNextAs id
{-# INLINE isNext #-}

-- | The same, in any case; the string is in lower case.
isNextCI :: Int -> B.ByteString -> ParserT st r e Bool
isNextCI = isNextAs \w -> if w - 0x41 < 26 then w + 0x20 else w
{-# INLINE isNextCI #-}

-- | Whether it does if this is done to the bytes of the input.
isNextAs :: (Word8 -> Word8) -> Int -> B.ByteString -> ParserT st r e Bool
isNextAs f (I# from) s = ParserT \_fp !_r eob s0 n st ->
    let !(I# len) = B.length s
        start = plusAddr# s0 from
        go i@(I# i#)
            | i >= B.length s = True
            | f (W8# (indexWord8OffAddr# start i#)) == BU.unsafeIndex s i = go (i + 1)
            | otherwise = False
     in case (from +# len) <=# minusAddr# eob s0 of
            1# | go 0 -> OK# st True s0 n
            _ -> OK# st False s0 n
{-# INLINE isNextAs #-}
