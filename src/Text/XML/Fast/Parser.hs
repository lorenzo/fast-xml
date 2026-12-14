-- | Parsing documents into the DOM of "Text.XML.Fast.Types".
module Text.XML.Fast.Parser (
    parse,
    parseWith,
    parseElement,
) where

import Data.ByteString qualified as B

import Text.XML.Fast.Internal.DOM (document)
import Text.XML.Fast.Internal.Encoding (prepare)
import Text.XML.Fast.Internal.Monad (runTop)
import Text.XML.Fast.Types

{- | Parse a complete document with 'defaultParseOptions'.

The input may be UTF-8 (with or without BOM), UTF-16 with a BOM, or
US-ASCII / ISO-8859-1 as declared in the XML declaration.
-}
parse :: B.ByteString -> Either XmlError Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> B.ByteString -> Either XmlError Document
parseWith opts input = do
    (env, bytes, fix) <- prepare opts input
    either (Left . fix) Right (runTop document env bytes)

{- | Parse just the root element of a document, skipping prolog and epilog
details. Convenience wrapper around 'parse'.
-}
parseElement :: B.ByteString -> Either XmlError Element
parseElement = fmap docRoot . parse
