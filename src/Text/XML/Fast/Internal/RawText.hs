{-# LANGUAGE MultiWayIf #-}

{- | Decoding of deferred text: character data that the compact DOM keeps
as a slice of the input because it contains references or carriage
returns, and decodes only when it is read.

The slices were checked when they were parsed (references are well formed
and declared, characters are legal), so nothing here validates. The
decoders still never read outside the slice, whatever it holds.
-}
module Text.XML.Fast.Internal.RawText (
    decodeRaw,
    decodeInto,
) where

import Control.Monad (when)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Map.Strict qualified as M
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (pokeByteOff)

import Text.XML.Fast.Internal.Lexer (encodeChar)

{- | Decode deferred text: references and line ends, as the parser would
have. @ents@ holds the replacement text of the declared plain-text
entities.

Predefined and character references never decode to more bytes than
they take up, so the common case writes into one buffer of the slice's
size in a single pass ('decodeInto'), copying the text between references
in bulk. A reference to a declared entity can expand, and switches to
'decodePieces'.
-}
decodeRaw :: M.Map B.ByteString B.ByteString -> B.ByteString -> B.ByteString
decodeRaw ents src = case BI.unsafeCreateUptoN' (B.length src) fill of
    (out, True) -> out
    (_, False) -> decodePieces ents src
  where
    fill dst = do
        n <- decodeInto src dst
        pure (max n 0, n >= 0)
{-# NOINLINE decodeRaw #-}

{- | Decode deferred text into a buffer of at least its length; returns the
number of bytes written, or -1 if the text refers to a declared entity
(which can expand: use 'decodeRaw'). Never reads outside the slice or
writes more than its length, whatever the slice holds.
-}
decodeInto :: B.ByteString -> Ptr Word8 -> IO Int
decodeInto src dst = BU.unsafeUseAsCString src \csrc -> loop (castPtr csrc) 0 0
  where
    len = B.length src
    byte i = BU.unsafeIndex src i

    -- The position of the next '&' or CR at or after @pos@, or @len@. Checks
    -- byte by byte up to @byteLimit@, then hands over to the (vectorised)
    -- 'B.findIndex', which only pays off for longer runs.
    nextSpecial !pos !byteLimit
        | pos >= len = len
        | pos >= byteLimit = case B.findIndex isSpecial (BU.unsafeDrop pos src) of
            Just k -> pos + k
            Nothing -> len
        | isSpecial (byte pos) = pos
        | otherwise = nextSpecial (pos + 1) byteLimit
    isSpecial w = w == 0x26 || w == 0x0D

    -- The ';' ending the reference that starts before @pos@, or @len@ if
    -- there is none (the parser rules that out, but the scan does not rely
    -- on it).
    semicolon !pos
        | pos >= len = len
        | byte pos == 0x3B = pos
        | otherwise = semicolon (pos + 1)

    -- Copy the plain text up to the next special byte, then decode it.
    loop :: Ptr Word8 -> Int -> Int -> IO Int
    loop srcPtr !srcPos !dstPos = do
        let !specialPos = nextSpecial srcPos (srcPos + 32)
            !plain = specialPos - srcPos
        when (plain > 0) (copyBytes (dst `plusPtr` dstPos) (srcPtr `plusPtr` srcPos) plain)
        let !dstPos' = dstPos + plain
        if
            | specialPos >= len -> pure dstPos'
            | byte specialPos == 0x0D -> lineEnd srcPtr specialPos dstPos'
            | otherwise -> reference srcPtr specialPos dstPos'

    -- At a CR: CRLF and CR both become LF.
    lineEnd srcPtr crPos dstPos = do
        pokeByteOff dst dstPos (0x0A :: Word8)
        let after = if crPos + 1 < len && byte (crPos + 1) == 0x0A then crPos + 2 else crPos + 1
        loop srcPtr after (dstPos + 1)

    -- At an '&'. Gives up (-1) on a declared entity, and on anything that is
    -- not a complete reference, which the parser does not let through.
    reference srcPtr ampPos dstPos
        | semiPos >= len = pure (-1)
        | byte (ampPos + 1) == 0x23 = do
            !n <- writeUtf8 dst dstPos (codeAt (ampPos + 2) semiPos)
            loop srcPtr (semiPos + 1) (dstPos + n)
        | otherwise = case predefinedAt (ampPos + 1) (semiPos - ampPos - 1) of
            0 -> pure (-1)
            w -> pokeByteOff dst dstPos w >> loop srcPtr (semiPos + 1) (dstPos + 1)
      where
        semiPos = semicolon (ampPos + 1)

    -- The code point of the digits in [i, k).
    codeAt i k
        | byte i == 0x78 = go16 (i + 1) 0
        | otherwise = go10 i 0
      where
        go10 !j !acc = if j >= k then acc else go10 (j + 1) (acc * 10 + fromIntegral (byte j) - 48)
        go16 !j !acc = if j >= k then acc else go16 (j + 1) (acc * 16 + hexValue (byte j))

    -- The byte a predefined entity name at i of length n stands for, or 0.
    predefinedAt i n = case byte i of
        0x61
            | n == 3 && byte (i + 1) == 0x6D && byte (i + 2) == 0x70 -> 0x26
            | n == 4 && byte (i + 1) == 0x70 && byte (i + 2) == 0x6F && byte (i + 3) == 0x73 -> 0x27
        0x6C | n == 2 && byte (i + 1) == 0x74 -> 0x3C
        0x67 | n == 2 && byte (i + 1) == 0x74 -> 0x3E
        0x71 | n == 4 && byte (i + 1) == 0x75 && byte (i + 2) == 0x6F && byte (i + 3) == 0x74 -> 0x22
        _ -> 0 :: Word8

{- | 'decodeRaw' for text that refers to declared entities, as a list of
pieces. Named references other than the predefined ones are looked up in
the plain-text entities; a missing one (an undeclared entity that the
parser was allowed to skip) decodes to nothing.
-}
decodePieces :: M.Map B.ByteString B.ByteString -> B.ByteString -> B.ByteString
decodePieces ents = B.concat . go
  where
    go s = case B.findIndex (\w -> w == 0x26 || w == 0x0D) s of
        Nothing -> [s | not (B.null s)]
        Just i ->
            let pre = BU.unsafeTake i s
                rest = BU.unsafeDrop (i + 1) s
                more
                    | BU.unsafeIndex s i == 0x0D =
                        "\n" : go (if not (B.null rest) && BU.unsafeHead rest == 0x0A then BU.unsafeTail rest else rest)
                    | otherwise =
                        let (ref, r) = B.break (== 0x3B) rest
                         in refText ref : go (B.drop 1 r)
             in if B.null pre then more else pre : more
    refText ref = case B.uncons ref of
        Just (0x23, num) -> encodeChar (charCode num)
        Just (c, _) | w <- predefinedByte c (B.length ref) ref, w /= 0 -> B.singleton w
        _ -> M.findWithDefault B.empty ref ents

-- | The byte a predefined entity name stands for, or 0.
predefinedByte :: Word8 -> Int -> B.ByteString -> Word8
predefinedByte c n ref = case c of
    0x61
        | n == 3 && ref == "amp" -> 0x26
        | n == 4 && ref == "apos" -> 0x27
    0x6C | n == 2 && ref == "lt" -> 0x3C
    0x67 | n == 2 && ref == "gt" -> 0x3E
    0x71 | n == 4 && ref == "quot" -> 0x22
    _ -> 0

-- | The value of the digits of a character reference (after @&#@).
charCode :: B.ByteString -> Int
charCode num = case B.uncons num of
    Just (0x78, h) -> B.foldl' (\a w -> a * 16 + hexValue w) 0 h
    _ -> B.foldl' (\a w -> a * 10 + fromIntegral w - 48) 0 num

-- | The value of a hexadecimal digit (already checked to be one).
hexValue :: Word8 -> Int
hexValue w
    | w <= 0x39 = fromIntegral w - 48
    | w >= 0x61 = fromIntegral w - 87
    | otherwise = fromIntegral w - 55
{-# INLINE hexValue #-}

-- | Write a code point as UTF-8; returns the number of bytes.
writeUtf8 :: Ptr Word8 -> Int -> Int -> IO Int
writeUtf8 p o c
    | c < 0x80 = w 0 c >> pure 1
    | c < 0x800 = w 0 (0xC0 .|. shiftR c 6) >> w 1 (0x80 .|. c .&. 0x3F) >> pure 2
    | c < 0x10000 =
        w 0 (0xE0 .|. shiftR c 12)
            >> w 1 (0x80 .|. shiftR c 6 .&. 0x3F)
            >> w 2 (0x80 .|. c .&. 0x3F)
            >> pure 3
    | otherwise =
        w 0 (0xF0 .|. shiftR c 18)
            >> w 1 (0x80 .|. shiftR c 12 .&. 0x3F)
            >> w 2 (0x80 .|. shiftR c 6 .&. 0x3F)
            >> w 3 (0x80 .|. c .&. 0x3F)
            >> pure 4
  where
    w i x = pokeByteOff p (o + i) (fromIntegral x :: Word8)
