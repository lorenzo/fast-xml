-- | Convenience functions for navigating the DOM.
module Text.XML.Fast.Query (
    children,
    childrenNamed,
    child,
    descendants,
    descendantsNamed,
    attr,
    textContent,
    ownText,
    stripWhitespace,
    localName,
    prefix,
    toText,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Text.XML.Fast.Types

-- | Child elements.
children :: Element -> [Element]
children e = [c | NodeElement c <- elementChildren e]
{-# INLINE children #-}

childrenNamed :: B.ByteString -> Element -> [Element]
childrenNamed n e = [c | NodeElement c <- elementChildren e, elementName c == n]
{-# INLINE childrenNamed #-}

-- | The first child element with the given name.
child :: B.ByteString -> Element -> Maybe Element
child n e = case childrenNamed n e of
    (c : _) -> Just c
    [] -> Nothing

-- | All descendant elements in document order (excluding the element itself).
descendants :: Element -> [Element]
descendants e = go e []
  where
    -- the descendants of an element, then @rest@: each element is visited
    -- once, so the cost is linear whatever the depth
    go x rest = foldr (\n r -> case n of NodeElement c -> c : go c r; _ -> r) rest (elementChildren x)

descendantsNamed :: B.ByteString -> Element -> [Element]
descendantsNamed n = filter ((== n) . elementName) . descendants

{- | The value of an attribute. May share the input buffer: see
"Text.XML.Fast#memory".
-}
attr :: B.ByteString -> Element -> Maybe B.ByteString
attr n e = go (elementAttrs e)
  where
    go [] = Nothing
    go (Attribute k v : rest) = if k == n then Just v else go rest
{-# INLINE attr #-}

{- | Concatenated character data (text and CDATA) of all descendants. When
there is a single piece, it is returned as it is, and may share the input
buffer: see "Text.XML.Fast#memory".
-}
textContent :: Element -> B.ByteString
textContent e = B.concat (go e [])
  where
    -- the pieces of an element, then @rest@ (linear whatever the depth)
    go x rest = foldr node rest (elementChildren x)
    node n rest = case n of
        NodeText t -> t : rest
        NodeCData t -> t : rest
        NodeElement c -> go c rest
        _ -> rest

{- | Character data directly inside the element. May share the input buffer
like 'textContent'.
-}
ownText :: Element -> B.ByteString
ownText e =
    B.concat
        [ t
        | n <- elementChildren e
        , t <- case n of
            NodeText x -> [x]
            NodeCData x -> [x]
            _ -> []
        ]

-- | Remove text nodes that consist only of whitespace, recursively.
stripWhitespace :: Element -> Element
stripWhitespace (Element n as kids) = Element n as (concatMap go kids)
  where
    go (NodeText t) | BC.all (\c -> c == ' ' || c == '\n' || c == '\t' || c == '\r') t = []
    go (NodeElement e) = [NodeElement (stripWhitespace e)]
    go x = [x]

-- | The part of a qualified name after the colon.
localName :: B.ByteString -> B.ByteString
localName n = case BC.elemIndex ':' n of
    Just i -> B.drop (i + 1) n
    Nothing -> n

-- | The prefix of a qualified name, if any.
prefix :: B.ByteString -> Maybe B.ByteString
prefix n = (`B.take` n) <$> BC.elemIndex ':' n

-- | Decode to 'T.Text'. All strings produced by the parser are valid UTF-8.
toText :: B.ByteString -> T.Text
toText = TE.decodeUtf8
{-# INLINE toText #-}
