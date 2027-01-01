-- | Characters and names in HTML.
module Text.HTML.Fast.Internal.Chars (
    isSpace,
    skipSpaces,
    isLetter,
    fixName,
    lowerCase,
    replaceNul,
    stripPrefixCI,
) where

import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Builder.Prim ((>$<), (>*<))
import Data.ByteString.Builder.Prim qualified as BP
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.Char (isAsciiLower, isAsciiUpper, toLower)
import Data.Word (Word8)

{- | White space in markup. The input has no CR (see @preprocess@), but text in
which references are decoded can have one.
-}
isSpace :: Word8 -> Bool
isSpace w = w == 0x20 || w == 0x0A || w == 0x09 || w == 0x0C || w == 0x0D
{-# INLINE isSpace #-}

skipSpaces :: B.ByteString -> B.ByteString
skipSpaces = B.dropWhile isSpace
{-# INLINE skipSpaces #-}

isLetter :: Char -> Bool
isLetter c = isAsciiLower c || isAsciiUpper c

-- | The name of a tag, attribute or doctype: in lower case, without U+0000.
fixName :: B.ByteString -> B.ByteString
fixName n
    | BC.any (\c -> isAsciiUpper c || c == '\0') n = replaceNul (lowerCase n)
    | otherwise = n

-- | In lower case. HTML ignores the case of ASCII letters only.
lowerCase :: B.ByteString -> B.ByteString
lowerCase = BC.map lower

lower :: Char -> Char
lower c = if isAsciiUpper c then toLower c else c

-- | With U+FFFD for each U+0000.
replaceNul :: B.ByteString -> B.ByteString
replaceNul t
    | B.elem 0 t = BL.toStrict (BB.toLazyByteString (BP.primMapByteStringBounded fixed t))
    | otherwise = t
  where
    fixed = BP.condB (== 0) (BP.liftFixedToBounded replacement) (BP.liftFixedToBounded BP.word8)
    replacement = const (0xEF, (0xBF, 0xBD)) >$< BP.word8 >*< BP.word8 >*< BP.word8

-- | Without this prefix, given in lower case, in any case.
stripPrefixCI :: B.ByteString -> B.ByteString -> Maybe B.ByteString
stripPrefixCI p s
    | B.length s >= B.length p && all same [0 .. B.length p - 1] = Just (BU.unsafeDrop (B.length p) s)
    | otherwise = Nothing
  where
    same i = lower (BC.index s i) == BC.index p i
