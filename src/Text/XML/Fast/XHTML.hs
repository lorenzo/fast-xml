{- | XHTML: parsing it with the named entities of HTML, and rendering it as
HTML that browsers read the same way.

@
import qualified Text.XML.Fast as X
import qualified Text.XML.Fast.XHTML as XHTML

toHtml :: ByteString -> Either X.XmlError ByteString
toHtml input = XHTML.renderHtml \<$> X.parseWith XHTML.xhtmlParseOptions input
@

The input must be well-formed XML. This is not a parser for HTML: @\<br>@
without an end tag, unquoted attributes and the like are errors.
-}
module Text.XML.Fast.XHTML (
    -- * Parsing
    xhtmlParseOptions,
    htmlEntities,

    -- * Rendering as HTML
    -- $rendering
    renderHtml,
    renderHtmlBuilder,
    renderHtmlElement,
    renderHtmlElementBuilder,
) where

import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, digitToInt, toLower)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T

import Text.XML.Fast.Internal.HtmlEntities (htmlEntityTable)
import Text.XML.Fast.Query (attr, ownText)
import Text.XML.Fast.Render (escapeAttr, escapeText)
import Text.XML.Fast.Types

{- | 'defaultParseOptions' with 'htmlEntities' as the 'optExtraEntities'. It
works with the @...With@ functions of every parser in this package.

Without them, a document that uses @&nbsp;@ either fails to parse, or, if it
has one of the XHTML 1 doctypes, loses the character: those refer to an
external DTD, which is never read, and XML then has a parser skip the
entities it does not know.
-}
xhtmlParseOptions :: ParseOptions
xhtmlParseOptions = defaultParseOptions{optExtraEntities = htmlEntities}

{- | All named character references of HTML (@nbsp@, @eacute@, @hellip@, ...)
with the text they stand for. They include every entity of XHTML 1.0 and
1.1. Two of those, @lang@ and @rang@, have since changed: they are U+27E8 and
U+27E9 here, as in browsers, and were U+2329 and U+232A in the XHTML DTDs.
-}
htmlEntities :: M.Map B.ByteString EntityText
htmlEntities = M.fromDistinctAscList (map entry (BC.split ' ' htmlEntityTable))
  where
    entry e =
        let (n, codes) = BC.break (== '=') e
         in (n, entityText (T.pack (map code (BC.split '+' (B.drop 1 codes)))))
    code = chr . BC.foldl' (\a c -> a * 16 + digitToInt c) 0
{-# NOINLINE htmlEntities #-}

{- $rendering
'Text.XML.Fast.Render.render' writes XML. Served as @text/html@, that can
mean something else: a browser takes @\<script src="a.js"/>@ and @\<div/>@ for
start tags, and puts the rest of the page inside them. The functions here
write HTML instead:

* Only the void elements of HTML (@br@, @img@, @meta@, ...) are written without
  an end tag, as @\<br/>@. Content in them, which HTML cannot express, is left
  out.
* The text of @script@ and @style@ is not escaped, since HTML does not decode
  references there. Where it contains a tag that would end the element early,
  such as @\<\/script>@, the @\<@ is written as an escape of JavaScript and
  JSON (@\\u003C@) or CSS (@\\3C@).
* CDATA sections become ordinary text.
* The document starts with @\<!DOCTYPE html>@, whatever its own doctype: XML
  is always displayed in standards mode, and this keeps it so.
* The XML declaration and processing instructions are left out, as are
  comments inside @script@, @style@, @title@, @textarea@ and @noscript@, where
  HTML has none (in @noscript@, when scripting is on).
* The content of @iframe@, @noembed@ and @noframes@ is left out: HTML reads it
  as text, and browsers never show it. The obsolete @xmp@ and @plaintext@,
  whose text HTML has no way to escape, are written as @pre@.
* A line end at the start of @pre@ and @textarea@ is doubled, because HTML
  ignores the first.
* Inside @svg@ and @math@, where HTML follows rules closer to XML's, empty
  elements are written as @\<path/>@ and all text is escaped.

Things to know:

* The output is UTF-8 and does not say so, now that the XML declaration is
  gone. Send a @charset@ in the @Content-Type@ header, or have a
  @\<meta charset="utf-8"/>@ in the document.
* Elements are recognised by their name as written, without regard to
  namespaces: @\<h:br/>@ is not taken for a @br@. HTML has no prefixes.
* HTML has its own rules for what can be where, and a browser moves or closes
  elements that break them, such as a @div@ in a @p@, or an HTML element right
  inside @svg@. This does not check them. It also adds a @tbody@ to a @table@
  that has its rows directly inside it, and reads names in lower case.
* The escape in a script means the same as the @\<@ in strings and regular
  expressions, which is where such a tag can be expected. It does not in a
  @String.raw@ template, nor in a @script@ that holds something else than
  JavaScript or JSON, such as an HTML template.
* It is not a sanitiser: scripts in the document are still there after it.
-}

-- | A document as HTML, in UTF-8.
renderHtml :: Document -> B.ByteString
renderHtml = BL.toStrict . BB.toLazyByteString . renderHtmlBuilder

-- | An element as HTML, in UTF-8, without a doctype.
renderHtmlElement :: Element -> B.ByteString
renderHtmlElement = BL.toStrict . BB.toLazyByteString . renderHtmlElementBuilder

renderHtmlBuilder :: Document -> BB.Builder
renderHtmlBuilder (Document pro root epi) =
    "<!DOCTYPE html>\n"
        <> foldMap misc (prologBefore pro)
        <> foldMap misc (prologAfter pro)
        <> renderHtmlElementBuilder root
        -- no line ends: after the root, HTML adds them to the body
        <> foldMap misc epi
  where
    misc (MiscComment c) = comment c
    misc (MiscInstruction _) = mempty

renderHtmlElementBuilder :: Element -> BB.Builder
renderHtmlElementBuilder = element (Context Html False)

-- | Where an element is, as far as it changes how HTML reads it.
data Context = Context
    { rules :: Rules
    , inNoscript :: Bool
    {- ^ With scripting on, HTML reads a @noscript@ as text up to the first
    @\<\/noscript>@, wherever that is.
    -}
    }

-- | The vocabulary whose parsing rules apply.
data Rules = Html | Svg | MathML

element :: Context -> Element -> BB.Builder
element ctx e@(Element n attrs kids) = case rules ctx of
    Html
        | name `S.member` voidElements -> emptyTag
        | name `S.member` unusedFallback -> tagged mempty
        | otherwise -> case name of
            "script" -> tagged (scriptText endTags (ownText e))
            "style" -> tagged (styleText endTags (ownText e))
            "title" -> tagged (foldMap escapeText (texts kids))
            "textarea" -> tagged (foldMap firstNewline (take 1 (texts kids)) <> foldMap escapeText (texts kids))
            "noscript" -> tagged (content ctx{inNoscript = True})
            "svg" -> embedded Svg
            "math" -> embedded MathML
            _
                | name `elem` ["pre", "listing"] -> preformatted n
                | name `elem` ["xmp", "plaintext"] -> preformatted "pre"
                | otherwise -> tagged (content ctx)
    Svg
        | name `elem` ["foreignobject", "desc", "title"] -> embedded Html
        | otherwise -> embedded Svg
    MathML
        | name `elem` ["mi", "mo", "mn", "ms", "mtext"] || htmlAnnotation -> embedded Html
        | name == "svg" -> embedded Svg
        | otherwise -> embedded MathML
  where
    name = lower n
    open t = "<" <> BB.byteString t <> foldMap attribute attrs
    attribute (Attribute k v) = " " <> BB.byteString k <> "=\"" <> escapeAttr v <> "\""
    emptyTag = open n <> "/>"
    taggedAs t body = open t <> ">" <> body <> "</" <> BB.byteString t <> ">"
    tagged = taggedAs n
    content c = foldMap (node c) kids
    preformatted t = taggedAs t (firstNewline (leadingText ctx kids) <> content ctx)
    -- an element of SVG or MathML, with content that follows these rules
    embedded rs
        | null kids = emptyTag
        | otherwise = tagged (content ctx{rules = rs})
    htmlAnnotation =
        name == "annotation-xml"
            && fmap lower (attr "encoding" e) `elem` [Just "text/html", Just "application/xhtml+xml"]
    -- the end tags that the text of a script or style must not contain
    endTags = ("/" <> name) : ["/noscript" | inNoscript ctx]

node :: Context -> Node -> BB.Builder
node ctx = \case
    NodeElement e -> element ctx e
    NodeText t -> escapeText t
    NodeCData t -> escapeText t
    NodeComment c
        | inNoscript ctx -> mempty
        | otherwise -> comment c
    NodeInstruction _ -> mempty

{- | HTML ends a comment that starts with @>@ or @->@ right there. XML does
not, so keep the comment from starting with them.
-}
comment :: B.ByteString -> BB.Builder
comment c = "<!--" <> (if ">" `B.isPrefixOf` c || "->" `B.isPrefixOf` c then " " else mempty) <> BB.byteString c <> "-->"

-- | The non-empty pieces of text directly in an element.
texts :: [Node] -> [B.ByteString]
texts kids = [t | Just t <- map nodeText kids, not (B.null t)]

nodeText :: Node -> Maybe B.ByteString
nodeText = \case
    NodeText t -> Just t
    NodeCData t -> Just t
    _ -> Nothing

-- | The text that the content starts with in the output, if it does.
leadingText :: Context -> [Node] -> B.ByteString
leadingText ctx = \case
    NodeInstruction _ : rest -> leadingText ctx rest
    NodeComment _ : rest | inNoscript ctx -> leadingText ctx rest
    k : rest | Just t <- nodeText k -> if B.null t then leadingText ctx rest else t
    _ -> B.empty

-- | The line end to add before text that starts with one.
firstNewline :: B.ByteString -> BB.Builder
firstNewline t = if "\n" `B.isPrefixOf` t then "\n" else mempty

{- | The text of a script, which must not contain these end tags. After a
@\<!--@, as in old scripts that are wrapped in a comment, a @\<script>@
makes HTML skip the next end tag, so it must not contain that either.
-}
scriptText :: [B.ByteString] -> B.ByteString -> BB.Builder
scriptText endTags t = escapeTags "u003C" endTags before <> escapeTags "u003C" ("script" : endTags) after
  where
    (before, after) = B.breakSubstring "<!--" t

-- | The text of a style sheet, which must not contain these end tags.
styleText :: [B.ByteString] -> B.ByteString -> BB.Builder
styleText = escapeTags "3C "

{- | Write text as it is, except for the @\<@ of these tags (in lower case,
without the @\<@), which becomes a backslash and @code@. A @\<@ that has a
backslash already, as in @'\\\<\/script>'@, gets no second one: that would
escape the first.
-}
escapeTags :: BB.Builder -> [B.ByteString] -> B.ByteString -> BB.Builder
escapeTags code tags = go
  where
    go t = case B.elemIndex 0x3C t of
        Nothing -> BB.byteString t
        Just i ->
            let (before, rest) = (B.take i t, B.drop (i + 1) t)
                escape = (if escaped before then mempty else "\\") <> code
             in BB.byteString before <> (if any (`isTag` rest) tags then escape else "<") <> go rest
    escaped before = odd (B.length (B.takeWhileEnd (== 0x5C) before))

{- | Whether the text starts with this tag name, in any case, and the name ends
there: @\<\/scripts@ is no end tag of a script.
-}
isTag :: B.ByteString -> B.ByteString -> Bool
isTag tag t = lower name == tag && BC.any endsName (B.take 1 rest)
  where
    (name, rest) = B.splitAt (B.length tag) t
    endsName c = c `elem` [' ', '\t', '\n', '\f', '\r', '/', '>']

-- | Elements with content for browsers that do not know them.
unusedFallback :: S.Set B.ByteString
unusedFallback = S.fromList ["iframe", "noembed", "noframes"]

voidElements :: S.Set B.ByteString
voidElements =
    S.fromList
        ["area", "base", "basefont", "bgsound", "br", "col", "embed", "frame", "hr", "img", "input", "keygen", "link", "meta", "param", "source", "track", "wbr"]

-- | ASCII text in lower case, as HTML compares names.
lower :: B.ByteString -> B.ByteString
lower = BC.map toLower
