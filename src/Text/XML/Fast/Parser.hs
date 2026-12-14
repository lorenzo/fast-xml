-- | Parsing documents into the DOM of "Text.XML.Fast.Types".
module Text.XML.Fast.Parser (
    parse,
    parseWith,
    parseElement,
) where

import Data.ByteString qualified as B
import FlatParse.Stateful (ask, eof, local, (<|>))

import Text.XML.Fast.Internal.Encoding (toUtf8)
import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Types

{- | Parse a complete document with 'defaultParseOptions'.

The input may be UTF-8 (with or without BOM), UTF-16 with a BOM, or
US-ASCII / ISO-8859-1 as declared in the XML declaration.
-}
parse :: B.ByteString -> Either XmlError Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> B.ByteString -> Either XmlError Document
parseWith opts input = case toUtf8 input of
    Left (off, msg) -> Left (XmlError off 1 (off + 1) msg)
    Right bs -> runTop document (initialEnv opts) bs

{- | Parse just the root element of a document, skipping prolog and epilog
details. Convenience wrapper around 'parse'.
-}
parseElement :: B.ByteString -> Either XmlError Element
parseElement = fmap docRoot . parse

document :: P Document
document = do
    (pro, env) <- prolog
    local (const env) do
        c <- peekByte
        if c /= 0x3C
            then failAt "expected the root element"
            else do
                markupKind >>= \case
                    MStartTag -> pure ()
                    _ -> failAt "expected the root element"
                elementNode >>= \case
                    NodeElement root -> do
                        epi <- miscs
                        eof <|> failAt "unexpected content after the root element"
                        pure (Document pro root epi)
                    _ -> failAt "expected the root element"

{- | After @<@. Builds the 'NodeElement' directly so that no intermediate
'Element' box is allocated.
-}
elementNode :: P Node
elementNode = do
    n <- name
    attrs <- startTagRest n
    wasEmptyTag >>= \case
        True -> pure (NodeElement (Element n attrs []))
        False -> do
            kids <- content False []
            endTag n
            pure (NodeElement (Element n attrs kids))

{- | Element content. In normal mode it stops after consuming @</@; in entity
mode (parsing replacement text) it stops at the end of input.

The node list is built in document order by (non-tail) recursion, so no
reversal is needed. @chunks@ holds the pending pieces of character data in
reverse; a single pending chunk is emitted as-is, so plain text is a
zero-copy slice of the input.
-}
content :: Bool -> [B.ByteString] -> P [Node]
content inEnt chunks0 = go chunks0
  where
    go chunks = do
        t <- charData
        let !chunks' = if B.null t then chunks else t : chunks
        c <- peekByte
        case c of
            0x3C -> do
                let emit rest = case chunks of
                        []
                            | B.null t -> rest
                            | otherwise -> NodeText t : rest
                        _ -> textNode chunks' rest
                    {-# INLINE emit #-}
                markupKind >>= \case
                    MStartTag -> do
                        e <- elementNode
                        rest <- go []
                        pure (emit (e : rest))
                    MEndTag
                        | inEnt -> failAt "end tag without matching start tag in entity replacement text"
                        | otherwise -> pure (emit [])
                    MComment -> do
                        x <- comment
                        rest <- go []
                        pure (emit (NodeComment x : rest))
                    MCData -> do
                        x <- cdataSection
                        rest <- go []
                        pure (emit (NodeCData x : rest))
                    MPI -> do
                        i <- instruction
                        rest <- go []
                        pure (emit (NodeInstruction i : rest))
            0x26 ->
                reference >>= \case
                    RefCode code -> go (encodeChar code : chunks')
                    RefEntity n -> do
                        (txt, simple) <- lookupGeneral n
                        if simple
                            then countExpansion (B.length txt) >> go (txt : chunks')
                            else do
                                nodes <- withEntityText n txt (content True [])
                                -- merge text at either edge of the expansion with the
                                -- surrounding character data
                                let (chunks1, mid) = case nodes of
                                        NodeText x : r -> (x : chunks', r)
                                        _ -> (chunks', nodes)
                                case unsnocText mid of
                                    Nothing -> go chunks1
                                    Just (mid', trailing) -> do
                                        rest <- go (maybe [] pure trailing)
                                        pure (textNode chunks1 (mid' ++ rest))
            0x0D -> do
                skipBytes 1
                env <- ask
                if envInEntity env
                    then go ("\r" : chunks')
                    else do
                        n <- peekByte
                        if n == 0x0A then skipBytes 1 else pure ()
                        go ("\n" : chunks')
            -1
                | inEnt -> pure (textNode chunks' [])
                | otherwise -> failAt "unexpected end of input: unclosed element"
            _ -> failAt "illegal character in content"

-- | Split off trailing text from a non-empty node list.
unsnocText :: [Node] -> Maybe ([Node], Maybe B.ByteString)
unsnocText [] = Nothing
unsnocText ns = case last ns of
    NodeText x -> Just (init ns, Just x)
    _ -> Just (ns, Nothing)

-- | Prepend the pending (reversed) chunks as one text node, if non-empty.
textNode :: [B.ByteString] -> [Node] -> [Node]
textNode [] rest = rest
textNode [t] rest = if B.null t then rest else NodeText t : rest
textNode ts rest = case B.concat (reverse ts) of
    t
        | B.null t -> rest
        | otherwise -> NodeText t : rest
