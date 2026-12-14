{- | The DOM parser's grammar, shared by "Text.XML.Fast.Parser" and by
"Text.XML.Fast.SAX", which builds the subtrees it is asked for with it.
-}
module Text.XML.Fast.Internal.DOM (
    document,
    element,
    elementNamed,
) where

import Data.ByteString qualified as B
import FlatParse.Stateful (local)

import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Internal.Prolog
import Text.XML.Fast.Types

document :: P Document
document = do
    (pro, env) <- prolog
    local (const env) do
        rootOpener
        root <- element
        epi <- documentEnd
        pure (Document pro root epi)

-- | After @<@.
element :: P Element
element =
    elementNode >>= \case
        NodeElement e -> pure e
        _ -> failAt "expected an element"

{- | After @<@. Builds the 'NodeElement' directly so that no intermediate
'Element' box is allocated.
-}
elementNode :: P Node
elementNode = name >>= \n -> elementNodeNamed n

-- | After the name @n@ of a start tag.
elementNamed :: B.ByteString -> P Element
elementNamed n =
    elementNodeNamed n >>= \case
        NodeElement e -> pure e
        _ -> failAt "expected an element"

elementNodeNamed :: B.ByteString -> P Node
elementNodeNamed n = do
    attrs <- startTagAttrs n
    startTagEnd >>= \case
        True -> pure (NodeElement (Element n attrs []))
        False -> do
            kids <- content False []
            endTag n
            pure (NodeElement (Element n attrs kids))
{-# INLINE elementNodeNamed #-}

{- | Element content. Normally it stops after consuming the @</@ of the end
tag. With @entityBody@ it parses the body of entity replacement text
instead, which ends at the end of its input and must not close an element
opened outside it.

@entityBody@ is about where this loop stops, not about the input: an
element nested in replacement text has an ordinary content loop, still
reading replacement text (see 'envInEntity').

The node list is built in document order by (non-tail) recursion, so no
reversal is needed. @chunks@ holds the pending pieces of character data in
reverse; a single pending chunk is emitted as-is, so plain text is a
zero-copy slice of the input.
-}
content :: Bool -> [B.ByteString] -> P [Node]
content entityBody chunks0 = go chunks0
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
                        | entityBody -> failAt "end tag without matching start tag in entity replacement text"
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
                                spliceExpansion chunks' nodes
            0x0D -> do
                lf <- lineEnd
                go (encodeChar lf : chunks')
            -1
                | entityBody -> pure (textNode chunks' [])
                | otherwise -> failAt "unexpected end of input: unclosed element"
            _ -> failAt "illegal character in content"

    {- Insert the nodes of an entity expansion that contains markup, merging
    text at either edge with the character data around it. With "a" pending,
    an expansion "b<x/>c" and "d" following, this makes
    [Text "ab", Element x, Text "cd"]: the leading "b" joins the pending
    chunks, and the trailing "c" becomes the pending chunk of what follows.
    -}
    spliceExpansion chunks nodes = do
        let (chunks1, mid) = case nodes of
                NodeText x : r -> (x : chunks, r)
                _ -> (chunks, nodes)
        case unsnocText mid of
            Nothing -> go chunks1
            Just (mid', trailing) -> do
                rest <- go (maybe [] pure trailing)
                pure (textNode chunks1 (mid' ++ rest))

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
