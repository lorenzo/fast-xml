{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

{- | Hand-written scanning primitives on top of flatparse's internal
representation. These are the hot loops of the parser.

@fast-html@ uses 'firstFlagged', 'loadWord', 'peekByte', 'peekByteAt' and
'skipBytes', which change only in a major release. All else here can change in
any.
-}
module Text.XML.Fast.Internal.Prim (
    byteClass,
    skipUntilClass,
    skipCharData,
    skipComment,
    skipPI,
    skipCData,
    skipAttr,
    peekByte,
    peekByteAt,
    matchEndName,
    skipBytes,
    skipNameChars,
    isNameStartCode,
    isNameCharCode,
    isXmlChar,
    skipSpaces,
    loadWord,
    firstFlagged,
) where

import Data.Bits ((.&.))
import Data.Word (Word8)
import FlatParse.Stateful (ParserT (..), pattern OK#)
import GHC.Exts
import GHC.Word (Word64 (..), Word8 (..))
import Language.Haskell.TH (litE, stringPrimL)

import Text.XML.Fast.Internal.Tables

#include "MachDeps.h"

-- | Class bits of a byte.
byteClass :: Word8 -> Word8
byteClass (W8# w) = W8# (indexWord8OffAddr# $(litE (stringPrimL stopTable)) (word2Int# (word8ToWord# w)))
{-# INLINE byteClass #-}

classAt :: Addr# -> Word#
classAt s =
    word8ToWord#
        (indexWord8OffAddr# $(litE (stringPrimL stopTable)) (word2Int# (word8ToWord# (indexWord8OffAddr# s 0#))))
{-# INLINE classAt #-}

{- | Advance while the current byte does not have any of the given class bits
set. Stops at the first such byte or at the end of input. Never fails.
-}
skipUntilClass :: Word8 -> ParserT st r e ()
skipUntilClass (W8# m') = ParserT \_fp !_r eob s0 n st ->
    let !m = word8ToWord# m'
        go s = case eqAddr# s eob of
            1# -> OK# st () s n
            _ -> case and# (classAt s) m of
                0## -> go (plusAddr# s 1#)
                _ -> OK# st () s n
     in go s0
{-# INLINE skipUntilClass #-}

{- | 'skipUntilClass', eight bytes at a time (SWAR). @skipWide m b1 b2 b3@
stops at the bytes of class @m@, which must be among @b1@, @b2@, @b3@,
@0xEF@ and the bytes below 0x20. A word is skipped whole when it contains
none of those. Otherwise the first of them in the word is found from the
test's result (the lowest flagged byte is exact: the tests only flag
false bytes above a true one) and classified with the table, which lets
TAB and LF through where the class does; the scan goes on after it. The
last few bytes, fewer than a word, are classified one by one. Never fails.
-}
skipWide :: Word8 -> Word8 -> Word8 -> Word8 -> ParserT st r e ()
skipWide (W8# m') (W8# b1) (W8# b2) (W8# b3) = ParserT \_fp !_r eob s0 n st ->
    -- 64-bit words even where 'Word#' is 32 bits (wasm32). The constants
    -- are passed to the loop rather than used as literals, which the code
    -- generator would build again in every iteration.
    let !m = word8ToWord# m'
        !(W64# ones0) = 0x0101010101010101
        !(W64# highs0) = 0x8080808080808080
        zero = wordToWord64# 0##
        bcast b = timesWord64# ones0 (wordToWord64# (word8ToWord# b))
        !(W64# ef0) = 0xEFEFEFEFEFEFEFEF
        !(W64# twenties0) = 0x2020202020202020
        start s = wide ones0 highs0 (bcast b1) (bcast b2) (bcast b3) ef0 twenties0 s
        wide ones highs s1 s2 s3 ef twenties s = case 8# <=# minusAddr# eob s of
            1# ->
                let x = loadWord s
                    hasZero y = and64# (and64# (subWord64# y ones) (not64# y)) highs
                    hits =
                        or64#
                            (or64# (hasZero (xor64# x s1)) (hasZero (xor64# x s2)))
                            ( or64#
                                (or64# (hasZero (xor64# x s3)) (hasZero (xor64# x ef)))
                                (and64# (and64# (subWord64# x twenties) (not64# x)) highs)
                            )
                 in case eqWord64# hits zero of
                        1# -> wide ones highs s1 s2 s3 ef twenties (plusAddr# s 8#)
                        _ -> candidate (plusAddr# s (firstFlagged hits))
            _ -> narrow s
        -- a byte the word test flagged: a stop byte, or one the class lets through
        candidate p = case and# (classAt p) m of
            0## -> start (plusAddr# p 1#)
            _ -> OK# st () p n
        -- classify the bytes left, fewer than a word, individually
        narrow s = case eqAddr# s eob of
            1# -> OK# st () s n
            _ -> case and# (classAt s) m of
                0## -> narrow (plusAddr# s 1#)
                _ -> OK# st () s n
     in -- a stop byte right away (typically the '<' of markup right after markup):
        -- answer from the table without loading a word
        case eqAddr# s0 eob of
            1# -> OK# st () s0 n
            _ -> case and# (classAt s0) m of
                0## -> start s0
                _ -> OK# st () s0 n
{-# INLINE skipWide #-}

{- | The offset of the lowest-addressed byte whose high bit is set in
@hits@ (which is not zero), for a word read with 'loadWord'.
-}
firstFlagged :: Word64# -> Int#
firstFlagged hits = word2Int# (uncheckedShiftRL# (ctz64# hits) 3#)
{-# INLINE firstFlagged #-}

{- | Eight bytes from memory, the first in the low byte (on a big-endian
machine too), so that borrows in the word tests run towards later bytes.
-}
loadWord :: Addr# -> Word64#
#if defined(WORDS_BIGENDIAN)
loadWord s = byteSwap64# (indexWord64OffAddr# s 0#)
#else
loadWord s = indexWord64OffAddr# s 0#
#endif
{-# INLINE loadWord #-}

-- | Character data: stops at @<@, @&@, @]@, CR, 0xEF and illegal controls.
skipCharData :: ParserT st r e ()
skipCharData = skipWide cText 0x3C 0x26 0x5D
{-# INLINE skipCharData #-}

-- | Inside a comment: stops at @-@, CR, 0xEF and illegal controls.
skipComment :: ParserT st r e ()
skipComment = skipWide cComment 0x2D 0x2D 0x2D
{-# INLINE skipComment #-}

{- | Inside a processing instruction: stops at @?@, CR, 0xEF and illegal
controls.
-}
skipPI :: ParserT st r e ()
skipPI = skipWide cPI 0x3F 0x3F 0x3F
{-# INLINE skipPI #-}

-- | Inside a CDATA section: stops at @]@, CR, 0xEF and illegal controls.
skipCData :: ParserT st r e ()
skipCData = skipWide cCData 0x5D 0x5D 0x5D
{-# INLINE skipCData #-}

{- | Inside an attribute value quoted with @q@: stops at @q@, @<@, @&@, TAB,
LF, CR, 0xEF and illegal controls.
-}
skipAttr :: Word8 -> ParserT st r e ()
skipAttr q
    | q == 0x22 = skipWide cAttrDQ 0x22 0x3C 0x26
    | otherwise = skipWide cAttrSQ 0x27 0x3C 0x26
{-# INLINE skipAttr #-}

-- | The current byte, or @-1@ at end of input. Does not consume.
peekByte :: ParserT st r e Int
-- One result constructor, with the byte computed as an unboxed value: with
-- two (end of input / byte), GHC turns the continuation into a join point
-- that receives the result boxed, allocating an 'I#' per peek.
peekByte = ParserT \_fp !_r eob s n st ->
    let !c = case eqAddr# s eob of
            1# -> -1#
            _ -> word2Int# (word8ToWord# (indexWord8OffAddr# s 0#))
     in OK# st (I# c) s n
{-# INLINE peekByte #-}

{- | The byte at the given offset from the current position, or @-1@ if that
is past the end of input. Only the end is checked: the offset must not be
negative.
-}
peekByteAt :: Int -> ParserT st r e Int
peekByteAt (I# i) = ParserT \_fp !_r eob s n st ->
    let !c = case i <# minusAddr# eob s of
            1# -> word2Int# (word8ToWord# (indexWord8OffAddr# s i))
            _ -> -1#
     in OK# st (I# c) s n
{-# INLINE peekByteAt #-}

{- | At the name of an end tag: if the next @len@ bytes equal the @len@ bytes
at @a@ and are followed by @>@ or whitespace, consume them and return
'True'; otherwise consume nothing and return 'False'.

The input side is bounds-checked; @a@ is not: it must point to @len@
readable bytes that stay alive during the call (the compact DOM passes the
element's name in the input, which flatparse keeps alive while parsing).
-}
matchEndName :: Addr# -> Int# -> ParserT st r e Bool
matchEndName a len = ParserT \_fp !_r eob s n st ->
    case len <# minusAddr# eob s of
        1# ->
            let same i = case i >=# len of
                    1# -> case indexWord8OffAddr# s len of
                        w -> case word8ToWord# w of
                            62## -> True
                            32## -> True
                            10## -> True
                            9## -> True
                            13## -> True
                            _ -> False
                    _ -> case eqWord8# (indexWord8OffAddr# s i) (indexWord8OffAddr# a i) of
                        1# -> same (i +# 1#)
                        _ -> False
             in if same 0# then OK# st True (plusAddr# s len) n else OK# st False s n
        _ -> OK# st False s n
{-# INLINE matchEndName #-}

{- | Skip @k@ bytes, which callers have already looked at with 'peekByte' /
'peekByteAt'. Still checked: it never moves past the end of the input (a
request for more bytes than are left stops at the end, where parsing then
fails), so a mistake in a caller cannot make the scanners read out of
bounds. A negative @k@ steps back over bytes just consumed; that is not
checked, so the caller must know that at least @-k@ bytes were consumed.

One result constructor, like 'peekByte': a failure branch would make GHC
box the results of the parsers that follow.
-}
skipBytes :: Int -> ParserT st r e ()
skipBytes (I# i) = ParserT \_fp !_r eob s n st ->
    let !s' = case i <=# minusAddr# eob s of
            1# -> plusAddr# s i
            _ -> eob
     in OK# st () s' n
{-# INLINE skipBytes #-}

-- | Skip XML whitespace (#x20 | #x9 | #xD | #xA). Never fails.
skipSpaces :: ParserT st r e ()
skipSpaces = ParserT \_fp !_r eob s0 n st ->
    let go s = case eqAddr# s eob of
            1# -> OK# st () s n
            _ -> case word8ToWord# (indexWord8OffAddr# s 0#) of
                0x20## -> go (plusAddr# s 1#)
                0x0A## -> go (plusAddr# s 1#)
                0x09## -> go (plusAddr# s 1#)
                0x0D## -> go (plusAddr# s 1#)
                _ -> OK# st () s n
     in go s0
{-# INLINE skipSpaces #-}

-- | Skip any number of XML NameChars. The input must be valid UTF-8.
skipNameChars :: ParserT st r e ()
skipNameChars = ParserT \_fp !_r eob s0 n st ->
    let go s = case eqAddr# s eob of
            1# -> OK# st () s n
            _ ->
                let b = word8ToWord# (indexWord8OffAddr# s 0#)
                 in case ltWord# b 0x80## of
                        1# -> case and# (classAt s) 0x08## of
                            0## -> OK# st () s n
                            _ -> go (plusAddr# s 1#)
                        _ -> case decode s eob of
                            (# c, len #) -> case isNameCharCode (I# c) of
                                True -> go (plusAddr# s len)
                                False -> OK# st () s n
     in go s0
{-# INLINE skipNameChars #-}

{- | Decode a non-ASCII UTF-8 sequence at the given address. Returns the code
point and the sequence length. Assumes valid UTF-8; returns a non-name code
point if the sequence would run past the end of input.
-}
decode :: Addr# -> Addr# -> (# Int#, Int# #)
decode s eob =
    let b0 = word2Int# (word8ToWord# (indexWord8OffAddr# s 0#))
        avail = minusAddr# eob s
        cont i = word2Int# (word8ToWord# (indexWord8OffAddr# s i)) `andI#` 0x3F#
     in if isTrue# (b0 <# 0xE0#)
            then
                if isTrue# (avail <# 2#)
                    then (# 0#, 1# #)
                    else (# ((b0 `andI#` 0x1F#) `uncheckedIShiftL#` 6#) `orI#` cont 1#, 2# #)
            else
                if isTrue# (b0 <# 0xF0#)
                    then
                        if isTrue# (avail <# 3#)
                            then (# 0#, 1# #)
                            else
                                (#
                                    ((b0 `andI#` 0x0F#) `uncheckedIShiftL#` 12#)
                                        `orI#` (cont 1# `uncheckedIShiftL#` 6#)
                                        `orI#` cont 2#
                                    , 3#
                                #)
                    else
                        if isTrue# (avail <# 4#)
                            then (# 0#, 1# #)
                            else
                                (#
                                    ((b0 `andI#` 0x07#) `uncheckedIShiftL#` 18#)
                                        `orI#` (cont 1# `uncheckedIShiftL#` 12#)
                                        `orI#` (cont 2# `uncheckedIShiftL#` 6#)
                                        `orI#` cont 3#
                                    , 4#
                                #)
{-# INLINE decode #-}

-- | XML 1.0 (5th edition) NameStartChar.
isNameStartCode :: Int -> Bool
isNameStartCode c
    | c < 0x80 = c < 256 && (byteClass (fromIntegral c) .&. cNameStart) /= 0
    | otherwise =
        (c >= 0xC0 && c <= 0xD6)
            || (c >= 0xD8 && c <= 0xF6)
            || (c >= 0xF8 && c <= 0x2FF)
            || (c >= 0x370 && c <= 0x37D)
            || (c >= 0x37F && c <= 0x1FFF)
            || (c >= 0x200C && c <= 0x200D)
            || (c >= 0x2070 && c <= 0x218F)
            || (c >= 0x2C00 && c <= 0x2FEF)
            || (c >= 0x3001 && c <= 0xD7FF)
            || (c >= 0xF900 && c <= 0xFDCF)
            || (c >= 0xFDF0 && c <= 0xFFFD)
            || (c >= 0x10000 && c <= 0xEFFFF)

-- | XML 1.0 (5th edition) NameChar.
isNameCharCode :: Int -> Bool
isNameCharCode c
    | c < 0x80 = (byteClass (fromIntegral c) .&. cName) /= 0
    | otherwise =
        isNameStartCode c
            || c == 0xB7
            || (c >= 0x300 && c <= 0x36F)
            || (c >= 0x203F && c <= 0x2040)

-- | The XML 1.0 @Char@ production.
isXmlChar :: Int -> Bool
isXmlChar c =
    c == 0x9
        || c == 0xA
        || c == 0xD
        || (c >= 0x20 && c <= 0xD7FF)
        || (c >= 0xE000 && c <= 0xFFFD)
        || (c >= 0x10000 && c <= 0x10FFFF)
