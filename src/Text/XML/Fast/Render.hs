{- | Serialising documents back to UTF-8 XML.

Rendering is the inverse of parsing: @parse . render == Right@ for any
document produced by the parser, with these exceptions:

* DTD-defaulted attributes are rendered explicitly.
* An @encoding@ in the XML declaration becomes @UTF-8@, since the output
  always is.
* A CR in a comment, CDATA section or processing instruction reads back
  as LF. The parser only produces one from a character reference in entity
  replacement text, and these constructs have no escapes to write it with.
-}
module Text.XML.Fast.Render (
    render,
    renderBuilder,
    renderElement,
    renderElementBuilder,
    renderNode,
    escapeText,
    escapeAttr,
) where

import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Word (Word8)

import Text.XML.Fast.Types

render :: Document -> B.ByteString
render = BL.toStrict . BB.toLazyByteString . renderBuilder

renderElement :: Element -> B.ByteString
renderElement = BL.toStrict . BB.toLazyByteString . renderElementBuilder

renderBuilder :: Document -> BB.Builder
renderBuilder (Document (Prolog decl before dt after) root epi) =
    maybe mempty xmlDecl decl
        <> foldMap misc before
        <> maybe mempty doctype dt
        <> foldMap misc after
        <> renderElementBuilder root
        <> foldMap misc epi
  where
    xmlDecl (XmlDecl v e s) =
        "<?xml version=\""
            <> BB.byteString v
            <> "\""
            -- the output is always UTF-8, whatever the input encoding was
            <> maybe mempty (const " encoding=\"UTF-8\"") e
            <> maybe mempty (\b -> " standalone=\"" <> (if b then "yes" else "no") <> "\"") s
            <> "?>\n"
    misc (MiscComment c) = comment c <> "\n"
    misc (MiscInstruction i) = instruction i <> "\n"
    doctype (Doctype n ext sub) =
        "<!DOCTYPE "
            <> BB.byteString n
            <> maybe mempty extID ext
            <> maybe mempty (\s -> " [" <> BB.byteString s <> "]") sub
            <> ">\n"
    extID (SystemID s) = " SYSTEM " <> lit s
    -- a document type declaration always has a system literal, possibly empty
    -- (only notations may omit it)
    extID (PublicID p s) = " PUBLIC " <> lit p <> " " <> lit s
    lit s = if B.elem 0x22 s then "'" <> BB.byteString s <> "'" else "\"" <> BB.byteString s <> "\""

renderElementBuilder :: Element -> BB.Builder
renderElementBuilder (Element n attrs kids) =
    "<"
        <> BB.byteString n
        <> foldMap attr attrs
        <> case kids of
            [] -> "/>"
            _ -> ">" <> foldMap renderNode kids <> "</" <> BB.byteString n <> ">"
  where
    attr (Attribute k v) = " " <> BB.byteString k <> "=\"" <> escapeAttr v <> "\""

renderNode :: Node -> BB.Builder
renderNode = \case
    NodeElement e -> renderElementBuilder e
    NodeText t -> escapeText t
    NodeCData t -> cdata t
    NodeComment c -> comment c
    NodeInstruction i -> instruction i

comment :: B.ByteString -> BB.Builder
comment c = "<!--" <> BB.byteString c <> "-->"

instruction :: Instruction -> BB.Builder
instruction (Instruction t d) =
    "<?" <> BB.byteString t <> (if B.null d then mempty else " " <> BB.byteString d) <> "?>"

-- | CDATA sections cannot contain @]]>@; split it across two sections.
cdata :: B.ByteString -> BB.Builder
cdata t0 = "<![CDATA[" <> go t0
  where
    go t = case B.breakSubstring "]]>" t of
        (a, b)
            | B.null b -> BB.byteString a <> "]]>"
            | otherwise -> BB.byteString a <> "]]]]><![CDATA[>" <> go (B.drop 3 b)

{- | Escape character data: @&@, @<@, @>@ and CR (so it survives line-ending
normalisation).
-}
escapeText :: B.ByteString -> BB.Builder
escapeText = escapeWith needs esc
  where
    needs w = w == 0x26 || w == 0x3C || w == 0x3E || w == 0x0D
    esc = \case
        0x26 -> "&amp;"
        0x3C -> "&lt;"
        0x3E -> "&gt;"
        _ -> "&#xD;"

{- | Escape an attribute value for use between double quotes. Whitespace other
than spaces is written as character references so that attribute value
normalisation gives back the same value.
-}
escapeAttr :: B.ByteString -> BB.Builder
escapeAttr = escapeWith needs esc
  where
    needs w = w == 0x26 || w == 0x3C || w == 0x22 || w == 0x09 || w == 0x0A || w == 0x0D
    esc = \case
        0x26 -> "&amp;"
        0x3C -> "&lt;"
        0x22 -> "&quot;"
        0x09 -> "&#x9;"
        0x0A -> "&#xA;"
        _ -> "&#xD;"

escapeWith :: (Word8 -> Bool) -> (Word8 -> BB.Builder) -> B.ByteString -> BB.Builder
escapeWith needs esc = go
  where
    go s = case B.findIndex needs s of
        Nothing -> BB.byteString s
        Just i -> BB.byteString (B.take i s) <> esc (B.index s i) <> go (B.drop (i + 1) s)
{-# INLINE escapeWith #-}
