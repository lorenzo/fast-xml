{- | Character references, as HTML reads them: with the semicolon missing
where old pages leave it out, and never an error.
-}
module Text.HTML.Fast.Internal.CharRef (
    Place (..),
    decodeRefs,
) where

import Data.Bits ((.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Char (chr, isAlphaNum, isAscii, isDigit, isHexDigit)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.IO.Unsafe (unsafeDupablePerformIO)

import Text.XML.Fast.Types (entityTextUtf8)
import Text.XML.Fast.XHTML (htmlEntities)

-- | Where a reference is: it matters for names without a semicolon.
data Place = InText | InAttribute
    deriving (Eq)

{- | Replace the character references. Text without any is returned as it is,
without a copy. What a reference stands for is at most twice as long as the
reference (the tests check that for all names).
-}
decodeRefs :: Place -> B.ByteString -> B.ByteString
decodeRefs place t0 = case next 0 t0 of
    Nothing -> t0
    Just (i, x, after) ->
        unsafeDupablePerformIO $ BI.createAndTrim (2 * B.length t0) \out ->
            replace out 0 t0 i x after
  where
    -- the next reference: where it starts, what it stands for and what follows
    next from t = case B.elemIndex 0x26 (BU.unsafeDrop from t) of
        Nothing -> Nothing
        Just k ->
            let i = from + k
             in case reference place (BU.unsafeDrop (i + 1) t) of
                    Just (x, after) -> Just (i, x, after)
                    Nothing -> next (i + 1) t
    replace :: Ptr Word8 -> Int -> B.ByteString -> Int -> B.ByteString -> B.ByteString -> IO Int
    replace out !at t i x after = do
        at' <- write out at (BU.unsafeTake i t)
        at'' <- write out at' x
        case next 0 after of
            Nothing -> write out at'' after
            Just (i', x', after') -> replace out at'' after i' x' after'
    write out at s = BU.unsafeUseAsCStringLen s \(p, n) -> copyBytes (out `plusPtr` at) (castPtr p) n >> pure (at + n)

-- | A reference, after its @&@: what it stands for, and what follows it.
reference :: Place -> B.ByteString -> Maybe (B.ByteString, B.ByteString)
reference place t = case BC.uncons t of
    -- these are most of them
    Just ('a', s) | Just after <- B.stripPrefix "mp;" s -> Just ("&", after)
    Just ('l', s) | Just after <- B.stripPrefix "t;" s -> Just ("<", after)
    Just ('g', s) | Just after <- B.stripPrefix "t;" s -> Just (">", after)
    Just ('q', s) | Just after <- B.stripPrefix "uot;" s -> Just ("\"", after)
    Just ('n', s) | Just after <- B.stripPrefix "bsp;" s -> Just ("\xC2\xA0", after)
    Just ('#', num)
        | Just (x, hex) <- BC.uncons num, x == 'x' || x == 'X' -> numeric 16 isHexDigit hex
        | otherwise -> numeric 10 isDigit num
    _ -> named place t

numeric :: Int -> (Char -> Bool) -> B.ByteString -> Maybe (B.ByteString, B.ByteString)
numeric base isDigitOf t
    | B.null digits = Nothing
    | otherwise = Just (TE.encodeUtf8 (T.singleton (character (B.foldl' add 0 digits))), fromMaybe rest (B.stripPrefix ";" rest))
  where
    (digits, rest) = BC.span isDigitOf t
    -- stays above the last code point once it gets there, without overflow
    add acc w = min 0x110000 (acc * base + digitValue w)
    digitValue w
        | w <= 0x39 = fromIntegral w - 0x30
        | otherwise = fromIntegral (w .|. 0x20) - 0x57

{- | The longest name that matches. All names are made of letters and digits,
so one with a semicolon can only be the whole run of them.
-}
named :: Place -> B.ByteString -> Maybe (B.ByteString, B.ByteString)
named place t
    | Just after <- B.stripPrefix ";" (B.drop (B.length run) t)
    , Just x <- M.lookup run htmlEntities =
        Just (entityTextUtf8 x, after)
    | otherwise = do
        n <- listToMaybe [n | k <- [longestLegacy, longestLegacy - 1 .. 2], let n = B.take k run, B.length n == k, S.member n legacyNames]
        x <- M.lookup n htmlEntities
        let after = B.drop (B.length n) t
        -- "?a=b&copy=c" in a link is a parameter
        if place == InAttribute && any continuesName (fst <$> BC.uncons after) then Nothing else Just (entityTextUtf8 x, after)
  where
    -- no more than can make a difference, as the run can be very long
    run = BC.takeWhile isNameChar (B.take (longestName + 1) t)
    isNameChar c = isAscii c && isAlphaNum c
    continuesName c = c == '=' || isNameChar c

{- | The character that a number stands for. Those from 0x80 to 0x9F are read
as windows-1252, where pages that use them mean it.
-}
character :: Int -> Char
character c
    | c == 0 || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF) = '\xFFFD'
    | c >= 0x80 && c <= 0x9F = T.index windows1252 (c - 0x80)
    | otherwise = chr c

-- | The characters at 0x80 to 0x9F. Five places are unassigned, and stay.
windows1252 :: T.Text
windows1252 =
    "\x20AC\x81\x201A\x192\x201E\x2026\x2020\x2021\x2C6\x2030\x160\x2039\x152\x8D\x17D\x8F\
    \\x90\x2018\x2019\x201C\x201D\x2022\x2013\x2014\x2DC\x2122\x161\x203A\x153\x9D\x17E\x178"

-- | The length of the longest name, @CounterClockwiseContourIntegral@.
longestName :: Int
longestName = maximum (map B.length (M.keys htmlEntities))
{-# NOINLINE longestName #-}

-- | The names that may come without a semicolon; 2 to 'longestLegacy' long.
legacyNames :: S.Set B.ByteString
legacyNames =
    S.fromList . BC.words $
        "AElig AMP Aacute Acirc Agrave Aring Atilde Auml COPY Ccedil ETH Eacute Ecirc Egrave \
        \Euml GT Iacute Icirc Igrave Iuml LT Ntilde Oacute Ocirc Ograve Oslash Otilde Ouml \
        \QUOT REG THORN Uacute Ucirc Ugrave Uuml Yacute aacute acirc acute aelig agrave amp \
        \aring atilde auml brvbar ccedil cedil cent copy curren deg divide eacute ecirc \
        \egrave eth euml frac12 frac14 frac34 gt iacute icirc iexcl igrave iquest iuml laquo \
        \lt macr micro middot nbsp not ntilde oacute ocirc ograve ordf ordm oslash otilde \
        \ouml para plusmn pound quot raquo reg sect shy sup1 sup2 sup3 szlig thorn times \
        \uacute ucirc ugrave uml uuml yacute yen yuml"

longestLegacy :: Int
longestLegacy = 6
