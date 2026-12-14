-- | Input encoding detection (XML 1.0 Appendix F) and transcoding to UTF-8.
module Text.XML.Fast.Internal.Encoding (
    prepare,
    toUtf8,
    Origin (..),
    inputOffset,

    -- * Streams
    Codec (..),
    detect,
    decodeChunk,
    flushCarry,
    inputLength,
    countChars,
) where

import Control.Monad (guard)
import Data.Bits (complement, popCount, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Char (toLower)
import Data.Text.Encoding qualified as TE
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff, pokeByteOff)

import Text.XML.Fast.Internal.Monad (Env, initialEnv, mkError)
import Text.XML.Fast.Types (ParseOptions, XmlError (..))

{- | What every front end does with its input first: transcode it to UTF-8,
and make the initial environment (whose limits depend on the size of the
input). Also returns what to apply to an error from parsing the UTF-8, so
that its offset is one into the input as given.
-}
prepare :: ParseOptions -> B.ByteString -> Either XmlError (Env, B.ByteString, XmlError -> XmlError)
prepare opts input = do
    (bytes, origin) <- toUtf8 input
    let fix e = e{errorOffset = inputOffset origin bytes (errorOffset e)}
    pure (initialEnv opts (B.length input), bytes, fix)

-- | How the UTF-8 that is parsed was made from the input.
data Origin
    = -- | the input itself, after a byte order mark of this many bytes
      Utf8From Int
    | -- | transcoded from UTF-16, after a byte order mark of this many bytes
      Utf16From Int
    | -- | transcoded from ISO-8859-1
      Latin1From

{- | The offset in the input of offset @off@ in the UTF-8 made from it. For
transcoded input, this counts the characters before the offset.
-}
inputOffset :: Origin -> B.ByteString -> Int -> Int
inputOffset origin utf8 off = case origin of
    Utf8From k -> k + off
    Latin1From -> chars
    -- two bytes per character, four for one outside the BMP (a surrogate pair)
    Utf16From k -> k + 2 * chars + 2 * astral
  where
    before = B.take off utf8
    chars = B.length (B.filter (\w -> w .&. 0xC0 /= 0x80) before)
    astral = B.length (B.filter (>= 0xF0) before)

{- | Detect the encoding of the input and return it as validated UTF-8, with
any byte order mark removed, and how it was made from the input. On failure the error's offset is into the
original input, and its line and column count the characters decoded
before it.
-}
toUtf8 :: B.ByteString -> Either XmlError (B.ByteString, Origin)
toUtf8 bs
    | B.isPrefixOf "\xEF\xBB\xBF" bs = from (Utf8From 3) $ declaredUtf8 =<< utf8 3 (BU.unsafeDrop 3 bs)
    | B.isPrefixOf "\xFF\xFE" bs = from (Utf16From 2) $ consistent utf16LE =<< utf16 False 2 (BU.unsafeDrop 2 bs)
    | B.isPrefixOf "\xFE\xFF" bs = from (Utf16From 2) $ consistent utf16BE =<< utf16 True 2 (BU.unsafeDrop 2 bs)
    | B.isPrefixOf "\x00\x3C\x00\x3F" bs = from (Utf16From 0) $ consistent utf16BE =<< utf16 True 0 bs
    | B.isPrefixOf "\x3C\x00\x3F\x00" bs = from (Utf16From 0) $ consistent utf16LE =<< utf16 False 0 bs
    | otherwise = case declaredEncoding bs of
        Nothing -> from (Utf8From 0) $ utf8 0 bs
        Just enc
            | enc `elem` utf8Names -> from (Utf8From 0) $ utf8 0 bs
            | enc `elem` asciiNames -> from (Utf8From 0) $ ascii bs
            | enc `elem` latin1Names ->
                if B.all (< 0x80) bs
                    then Right (bs, Utf8From 0)
                    else Right (TE.encodeUtf8 (TE.decodeLatin1 bs), Latin1From)
            | enc `elem` utf16LE ->
                atStart "document declares UTF-16 but has no byte order mark"
            | otherwise -> atStart ("unsupported encoding: " ++ BC.unpack enc)
  where
    from origin = fmap (\b -> (b, origin))
    atStart msg = Left (mkError bs 0 msg)
    -- the encoding found from the first bytes must agree with the declared
    -- one (§4.3.3, Appendix F)
    consistent names b = case declaredEncoding b of
        Just enc
            | enc `notElem` names ->
                atStart ("byte order or encoding contradicts declared encoding " ++ BC.unpack enc)
        _ -> Right b
    -- after a UTF-8 byte order mark: UTF-8, or ASCII (a subset of it)
    declaredUtf8 b = case declaredEncoding b of
        Just enc
            | enc `elem` asciiNames -> ascii b
            | enc `notElem` utf8Names -> atStart ("byte order mark contradicts declared encoding " ++ BC.unpack enc)
        _ -> Right b
    ascii b = case B.findIndex (>= 0x80) b of
        Nothing -> Right b
        Just i -> Left ((mkError b i "non-ASCII byte in a document declared US-ASCII"){errorOffset = B.length bs - B.length b + i})
    utf8 off b
        | B.isValidUtf8 b = Right b
        | otherwise =
            let (n, _) = TE.validateUtf8Chunk b
             in Left ((mkError b n "invalid UTF-8 byte sequence"){errorOffset = off + n})
    -- a second byte order mark is a character (U+FEFF) and not allowed
    -- before the document, as in UTF-8
    utf16 be off b = utf16ToUtf8 be off b

{- | Transcode UTF-16 (big-endian if the flag is set) to UTF-8 in one pass,
into one buffer. On failure, the error's offset is that of the offending
bytes plus @base@ (where the UTF-16 data starts in the original input),
and its line and column are found from the text decoded before them.
Rejects an odd number of bytes and unpaired surrogates.
-}
utf16ToUtf8 :: Bool -> Int -> B.ByteString -> Either XmlError B.ByteString
utf16ToUtf8 be base src
    | odd n = do
        before <- utf16ToUtf8 be base (B.take (n - 1) src)
        Left (errorAfter before (n - 1) "invalid UTF-16 input: odd number of bytes")
    | otherwise = case BI.unsafeCreateUptoN' (n + n `div` 2) fill of
        -- each 2-byte unit becomes at most 3 bytes, a 4-byte pair 4 bytes
        (out, Nothing) -> Right out
        (before, Just bad) -> Left (errorAfter before bad "invalid UTF-16 input: unpaired surrogate")
  where
    n = B.length src
    errorAfter before i msg = (mkError before (B.length before) msg){errorOffset = base + i}
    -- the unit at byte i; i + 1 < n because n is even and i < n
    unit i =
        let hi = fromIntegral (BU.unsafeIndex src (if be then i else i + 1)) :: Int
            lo = fromIntegral (BU.unsafeIndex src (if be then i + 1 else i))
         in hi `shiftL` 8 .|. lo
    fill :: Ptr Word8 -> IO (Int, Maybe Int)
    fill p = go 0 0
      where
        w o x = pokeByteOff p o (fromIntegral x :: Word8)
        go !i !o
            | i >= n = pure (o, Nothing)
            | c < 0x80 = w o c >> go (i + 2) (o + 1)
            | c < 0x800 = do
                w o (0xC0 .|. c `shiftR` 6)
                w (o + 1) (0x80 .|. c .&. 0x3F)
                go (i + 2) (o + 2)
            | c < 0xD800 || c > 0xDFFF = do
                w o (0xE0 .|. c `shiftR` 12)
                w (o + 1) (0x80 .|. c `shiftR` 6 .&. 0x3F)
                w (o + 2) (0x80 .|. c .&. 0x3F)
                go (i + 2) (o + 3)
            | c <= 0xDBFF && i + 3 < n
            , d <- unit (i + 2)
            , d >= 0xDC00 && d <= 0xDFFF = do
                let cp = 0x10000 + ((c - 0xD800) `shiftL` 10) + (d - 0xDC00)
                w o (0xF0 .|. cp `shiftR` 18)
                w (o + 1) (0x80 .|. cp `shiftR` 12 .&. 0x3F)
                w (o + 2) (0x80 .|. cp `shiftR` 6 .&. 0x3F)
                w (o + 3) (0x80 .|. cp .&. 0x3F)
                go (i + 4) (o + 4)
            | otherwise = pure (o, Just i)
          where
            c = unit i

{- | The @encoding@ pseudo-attribute of an XML declaration, lowercased, if
the input starts with one. Runs before transcoding, on bytes in an
ASCII-compatible encoding, so it only recognises the declaration: the
parser checks it properly later. @<?xml@ must be followed by whitespace
(@<?xml-stylesheet ...?>@ is a processing instruction), and the
pseudo-attributes are read in order: @version@, then @encoding@.
-}
declaredEncoding :: B.ByteString -> Maybe B.ByteString
declaredEncoding bs = do
    rest <- B.stripPrefix "<?xml" bs
    (c, _) <- BC.uncons rest
    guard (isSp c)
    pseudoAttributes rest
  where
    pseudoAttributes r0 = do
        let r1 = BC.dropWhile isSp r0
            (nm, r2) = BC.span isAsciiLower r1
        r3 <- BC.stripPrefix "=" (BC.dropWhile isSp r2)
        (q, r4) <- BC.uncons (BC.dropWhile isSp r3)
        guard (q == '"' || q == '\'')
        let (value, r5) = BC.break (== q) r4
        case nm of
            "version" -> pseudoAttributes (B.drop 1 r5)
            "encoding" -> Just (BC.map toLower value)
            _ -> Nothing
    isAsciiLower c = c >= 'a' && c <= 'z'
    isSp c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

utf8Names, asciiNames, latin1Names, utf16LE, utf16BE :: [B.ByteString]
utf8Names = ["utf-8", "utf8"]
asciiNames = ["us-ascii", "ascii"]
latin1Names = ["iso-8859-1", "iso_8859-1", "latin1", "latin-1", "l1", "iso-ir-100", "cp819"]
utf16LE = ["utf-16", "utf-16le", "ucs-2"]
utf16BE = ["utf-16", "utf-16be", "ucs-2"]

--------------------------------------------------------------------------------
-- Streams

-- | How a stream is decoded to UTF-8.
data Codec
    = CodecUtf8
    | -- | UTF-8 that must be ASCII (declared US-ASCII)
      CodecAscii
    | CodecLatin1
    | -- | UTF-16, big-endian if set
      CodecUtf16 Bool

{- | Choose the codec of a stream from its first bytes (up to the end of an
XML declaration, if it has one), by the rules of 'toUtf8'. Returns the
length of the byte order mark too.
-}
detect :: B.ByteString -> Either XmlError (Int, Codec)
detect bs
    | B.isPrefixOf "\xEF\xBB\xBF" bs =
        (3,) <$> case declaredEncoding (B.drop 3 bs) of
            Just enc
                | enc `elem` asciiNames -> Right CodecAscii
                | enc `notElem` utf8Names -> atStart ("byte order mark contradicts declared encoding " ++ BC.unpack enc)
            _ -> Right CodecUtf8
    | B.isPrefixOf "\xFF\xFE" bs = (2,) <$> utf16 False utf16LE (B.drop 2 bs)
    | B.isPrefixOf "\xFE\xFF" bs = (2,) <$> utf16 True utf16BE (B.drop 2 bs)
    | B.isPrefixOf "\x00\x3C\x00\x3F" bs = (0,) <$> utf16 True utf16BE bs
    | B.isPrefixOf "\x3C\x00\x3F\x00" bs = (0,) <$> utf16 False utf16LE bs
    | otherwise =
        (0,) <$> case declaredEncoding bs of
            Nothing -> Right CodecUtf8
            Just enc
                | enc `elem` utf8Names -> Right CodecUtf8
                | enc `elem` asciiNames -> Right CodecAscii
                | enc `elem` latin1Names -> Right CodecLatin1
                | enc `elem` utf16LE -> atStart "document declares UTF-16 but has no byte order mark"
                | otherwise -> atStart ("unsupported encoding: " ++ BC.unpack enc)
  where
    atStart msg = Left (mkError B.empty 0 msg)
    -- the declared encoding must agree with the byte order (an error in the
    -- prefix decoded here is found again, and reported, when decoding)
    utf16 be names b =
        let m = min 4096 (B.length b) .&. complement 1
         in case utf16ToUtf8 be 0 (B.take m b) of
                Right txt
                    | Just enc <- declaredEncoding txt
                    , enc `notElem` names ->
                        atStart ("byte order or encoding contradicts declared encoding " ++ BC.unpack enc)
                _ -> Right (CodecUtf16 be)

{- | Decode the next chunk of a stream, after the bytes carried over from
the previous one (a character split between the two), which start at
offset @off@ in the input. Returns the UTF-8 decoded and what to carry
over to the next chunk; or, at invalid input, the UTF-8 decoded before
it, its offset in the input, and the message.
-}
decodeChunk ::
    Codec -> Int -> B.ByteString -> B.ByteString -> Either (B.ByteString, Int, String) ([B.ByteString], B.ByteString)
decodeChunk codec off carry chunk = case codec of
    CodecUtf8 -> utf8Chunk off carry chunk
    CodecAscii -> case B.findIndex (>= 0x80) chunk of
        Nothing -> Right ([chunk], B.empty)
        Just i -> Left (B.take i chunk, off + i, "non-ASCII byte in a document declared US-ASCII")
    CodecLatin1
        | B.all (< 0x80) chunk -> Right ([chunk], B.empty)
        | otherwise -> Right ([TE.encodeUtf8 (TE.decodeLatin1 chunk)], B.empty)
    CodecUtf16 be ->
        let joined = carry <> chunk
            n = B.length joined
            even' = n .&. complement 1
            -- a high surrogate waits for the low one in the next chunk
            m
                | even' >= 2 && highSurrogate (B.drop (even' - 2) joined) = even' - 2
                | otherwise = even'
            body = B.take m joined
         in case utf16ToUtf8 be 0 body of
                Right out -> Right ([out], B.drop m joined)
                Left e ->
                    let i = errorOffset e
                        before = either (const B.empty) id (utf16ToUtf8 be 0 (B.take i body))
                     in Left (before, off + i, errorMessage e)
      where
        highSurrogate u =
            let hi = BU.unsafeIndex u (if be then 0 else 1)
             in hi >= 0xD8 && hi <= 0xDB

-- | At the end of a stream: the error for the bytes carried over, if any.
flushCarry :: Codec -> Int -> B.ByteString -> Maybe (Int, String)
flushCarry codec off carry
    | B.null carry = Nothing
    | otherwise = Just case codec of
        CodecUtf16 _
            | B.length carry == 1 -> (off, "invalid UTF-16 input: odd number of bytes")
            | otherwise -> (off, "invalid UTF-16 input: unpaired surrogate")
        _ -> (off, "invalid UTF-8 byte sequence")

{- | UTF-8: validate the chunk, except for a character split at its end,
carried over; first complete the character carried over from before.
-}
utf8Chunk :: Int -> B.ByteString -> B.ByteString -> Either (B.ByteString, Int, String) ([B.ByteString], B.ByteString)
utf8Chunk off carry chunk
    | B.null carry = body off [] chunk
    | otherwise =
        let k = min (seqLength (BU.unsafeHead carry) - B.length carry) (B.length chunk)
            c = carry <> B.take k chunk
         in if B.length c < seqLength (BU.unsafeHead c)
                then Right ([], c)
                else
                    if B.isValidUtf8 c
                        then body (off + B.length c) [c] (B.drop k chunk)
                        else Left (B.empty, off, invalid)
  where
    invalid = "invalid UTF-8 byte sequence"
    body o done b =
        let m = completeLength b
            valid = B.take m b
         in if B.isValidUtf8 valid
                then Right (reverse (valid : done), B.drop m b)
                else
                    let (i, _) = TE.validateUtf8Chunk valid
                     in Left (B.concat (reverse (B.take i valid : done)), o + i, invalid)

-- | The length of the sequence a UTF-8 lead byte starts (1 for a bad one).
seqLength :: Word8 -> Int
seqLength w
    | w < 0xC0 = 1
    | w < 0xE0 = 2
    | w < 0xF0 = 3
    | w < 0xF8 = 4
    | otherwise = 1

-- | The length of the part of a chunk that does not end in a split character.
completeLength :: B.ByteString -> Int
completeLength b = go (n - 1)
  where
    n = B.length b
    go j
        | j < 0 || j < n - 3 = n
        | w .&. 0xC0 == 0x80 = go (j - 1)
        | seqLength w > n - j = j
        | otherwise = n
      where
        w = BU.unsafeIndex b j

-- | The bytes of the input that this UTF-8, decoded from it, came from.
inputLength :: Codec -> B.ByteString -> Int
inputLength codec b = case codec of
    CodecUtf8 -> B.length b
    CodecAscii -> B.length b
    CodecLatin1 -> countChars b
    CodecUtf16 _ -> 2 * countChars b + 2 * B.foldl' (\k w -> if w >= 0xF0 then k + 1 else k) 0 b

-- | The characters in valid UTF-8: the bytes that are not continuation bytes.
countChars :: B.ByteString -> Int
countChars (BI.BS fp len) = BI.accursedUnutterablePerformIO $ withForeignPtr fp \p ->
    let go :: Int -> Int -> IO Int
        go !i !cont
            | i + 8 <= len = do
                w <- peekByteOff p i :: IO Word64
                -- a continuation byte has its top bit set and the next clear
                let c = popCount (w .&. complement (w `shiftL` 1) .&. 0x8080808080808080)
                go (i + 8) (cont + c)
            | i < len = do
                w <- peekByteOff p i :: IO Word8
                go (i + 1) (if w .&. 0xC0 == 0x80 then cont + 1 else cont)
            | otherwise = pure (len - cont)
     in go 0 0
