-- | Input encoding detection (XML 1.0 Appendix F) and transcoding to UTF-8.
module Text.XML.Fast.Internal.Encoding (
    toUtf8,
) where

import Control.Exception (SomeException, evaluate, try)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe qualified as BU
import Data.Char (toLower)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.IO.Unsafe (unsafePerformIO)

{- | Detect the encoding of the input and return it as validated UTF-8, with
any byte order mark removed. On failure returns a byte offset (into the
original input) and a message.
-}
toUtf8 :: B.ByteString -> Either (Int, String) B.ByteString
toUtf8 bs
    | B.isPrefixOf "\xEF\xBB\xBF" bs = consistent utf8Names =<< utf8 3 (BU.unsafeDrop 3 bs)
    | B.isPrefixOf "\xFF\xFE" bs = consistent utf16Names =<< utf16 TE.decodeUtf16LE (BU.unsafeDrop 2 bs)
    | B.isPrefixOf "\xFE\xFF" bs = consistent utf16Names =<< utf16 TE.decodeUtf16BE (BU.unsafeDrop 2 bs)
    | B.isPrefixOf "\x00\x3C\x00\x3F" bs = utf16 TE.decodeUtf16BE bs
    | B.isPrefixOf "\x3C\x00\x3F\x00" bs = utf16 TE.decodeUtf16LE bs
    | otherwise = case declaredEncoding bs of
        Nothing -> utf8 0 bs
        Just enc
            | enc `elem` utf8Names -> utf8 0 bs
            | enc `elem` ["iso-8859-1", "iso_8859-1", "latin1", "latin-1", "l1", "iso-ir-100", "cp819"] ->
                if B.all (< 0x80) bs then Right bs else Right (TE.encodeUtf8 (TE.decodeLatin1 bs))
            | enc `elem` utf16Names ->
                Left (0, "document declares UTF-16 but has no byte order mark")
            | otherwise -> Left (0, "unsupported encoding: " ++ BC.unpack enc)
  where
    utf8Names = ["utf-8", "utf8", "us-ascii", "ascii"]
    utf16Names = ["utf-16", "utf-16le", "utf-16be", "ucs-2"]
    -- a byte order mark must agree with the declared encoding (§4.3.3)
    consistent names b = case declaredEncoding b of
        Just enc
            | enc `notElem` names ->
                Left (0, "byte order mark contradicts declared encoding " ++ BC.unpack enc)
        _ -> Right b
    utf8 off b
        | B.isValidUtf8 b = Right b
        | otherwise =
            let (n, _) = TE.validateUtf8Chunk b
             in Left (off + n, "invalid UTF-8 byte sequence")
    utf16 dec b = case unsafePerformIO (try (evaluate (dec b))) of
        Left (_ :: SomeException) -> Left (0, "invalid UTF-16 input")
        Right t -> Right (TE.encodeUtf8 (stripBom t))
    stripBom t = case T.uncons t of
        Just ('\xFEFF', r) -> r
        _ -> t

-- | Extract the @encoding@ pseudo-attribute of an XML declaration, lowercased.
declaredEncoding :: B.ByteString -> Maybe B.ByteString
declaredEncoding bs
    | not ("<?xml" `B.isPrefixOf` bs) = Nothing
    | otherwise =
        let decl = fst (B.breakSubstring "?>" (B.take 512 bs))
            (_, rest) = B.breakSubstring "encoding" decl
         in if B.null rest
                then Nothing
                else
                    let r1 = BC.dropWhile isSp (B.drop 8 rest)
                     in case BC.uncons r1 of
                            Just ('=', r2) -> case BC.uncons (BC.dropWhile isSp r2) of
                                Just (q, r3)
                                    | q == '"' || q == '\'' ->
                                        Just (BC.map toLower (BC.takeWhile (/= q) r3))
                                _ -> Nothing
                            _ -> Nothing
  where
    isSp c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
