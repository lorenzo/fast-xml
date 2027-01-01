{- | The tokenizer of the HTML standard: it splits any input at all, however
malformed, into tags, text and comments. There are no errors.

@
import Text.HTML.Fast.Tokenizer

links :: ByteString -> [ByteString]
links page = [attrValue a | StartTag "a" as _ \<- tokenize page, a \<- as, attrName a == "href"]
@

Tokens are not a tree: end tags can be missing or misplaced, as they are in
the input.

Strings are UTF-8. As in "Text.XML.Fast#memory", they are slices of the
input where nothing in them had to change, and keep all of it in memory: use
'Data.ByteString.copy' on those you keep for long.
-}
module Text.HTML.Fast.Tokenizer (
    Token (..),
    DoctypeToken (..),
    Attribute (..),
    tokenize,

    -- * One token at a time
    -- $steps
    nextToken,
    Mode (..),
    modeAfter,
    preprocess,
) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Builder.Prim ((>$<), (>*<))
import Data.ByteString.Builder.Prim qualified as BP
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower)
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import GHC.Generics (Generic)

import Text.HTML.Fast.Internal.CharRef
import Text.XML.Fast.Types (Attribute (..))

data Token
    = {- | Name, attributes, and whether the tag is marked as self-closing with a
      @/@ at its end, which only makes a difference in @svg@ and @math@. The
      names of the tag and the attributes are in lower case. Of attributes
      with the same name, only the first is there.
      -}
      StartTag !B.ByteString ![Attribute] !Bool
    | -- | Attributes of an end tag mean nothing, and are left out.
      EndTag !B.ByteString
    | -- | Never empty, and never next to another 'Text'.
      Text !B.ByteString
    | Comment !B.ByteString
    | {- | @\<?target data>@, a recent addition to HTML. Older browsers
      read it as a comment, as @\<?xml ...?>@ still is.
      -}
      Instruction !B.ByteString !B.ByteString
    | Doctype !DoctypeToken
    deriving (Eq, Show, Generic, NFData)

data DoctypeToken = DoctypeToken
    { doctypeName :: !(Maybe B.ByteString)
    , doctypePublic :: !(Maybe B.ByteString)
    , doctypeSystem :: !(Maybe B.ByteString)
    , doctypeForceQuirks :: !Bool
    -- ^ The doctype is malformed, and puts a browser in quirks mode.
    }
    deriving (Eq, Show, Generic, NFData)

{- | The tokens of a page, produced lazily. The input can be any bytes: see
'preprocess'.

How HTML reads what follows a start tag depends on what the tag does to the
tree, which is not known here. This goes by the name of the tag alone
('modeAfter'), which is right for nearly all pages, but not where a browser
ignores the tag, as it does a @style@ in a @select@, or where it is in @svg@
or @math@: the content of a @title@, @style@ or @script@ there is taken for
that of the HTML element, and a CDATA section for a comment. @noscript@ is
read as if scripting is off.
-}
tokenize :: B.ByteString -> [Token]
tokenize = go Markup . preprocess
  where
    go mode s = case nextToken mode s of
        Nothing -> []
        Just (t, rest) -> t : go (next mode t) rest
    next mode = \case
        StartTag n _ _ -> modeAfter n
        EndTag _ -> Markup
        _ -> mode

{- $steps
For a parser that builds a tree, and so knows how to read what comes next.
-}

{- | How to read the input: a state of the tokenizer in the HTML standard.

The modes for elements with only text have the name of the element whose end
tag ends the text. 'Nothing' is for a fragment of HTML in such an element:
there, no end tag does.
-}
data Mode
    = Markup
    | -- | 'Markup' in @svg@ or @math@, where there are CDATA sections.
      ForeignMarkup
    | -- | Text and character references.
      EscapableText !(Maybe B.ByteString)
    | -- | Only text.
      RawText !(Maybe B.ByteString)
    | -- | The text of a script.
      ScriptText !(Maybe B.ByteString)
    | -- | Only text, up to the end of the input.
      PlainText
    deriving (Eq, Show)

{- | How to read the input after the start tag of this HTML element, if it
became part of the tree.
-}
modeAfter :: B.ByteString -> Mode
modeAfter n = case n of
    "title" -> EscapableText (Just n)
    "textarea" -> EscapableText (Just n)
    "style" -> RawText (Just n)
    "xmp" -> RawText (Just n)
    "iframe" -> RawText (Just n)
    "noembed" -> RawText (Just n)
    "noframes" -> RawText (Just n)
    "script" -> ScriptText (Just n)
    "plaintext" -> PlainText
    _ -> Markup

{- | Make the input fit for 'nextToken', as the standard says: without a byte
order mark, with U+FFFD for what is not UTF-8, and with each CR or CR LF as
LF. Input that needs no change is not copied.
-}
preprocess :: B.ByteString -> B.ByteString
preprocess = newlines . utf8 . dropBom
  where
    dropBom s = fromMaybe s (B.stripPrefix "\xEF\xBB\xBF" s)
    utf8 s = if B.isValidUtf8 s then s else TE.encodeUtf8 (TE.decodeUtf8Lenient s)
    newlines s
        | B.elem 0x0D s = fst (B.unfoldrN (B.length s) (nextByte s) 0)
        | otherwise = s
    nextByte s i
        | i >= B.length s = Nothing
        | w /= 0x0D = Just (w, i + 1)
        | "\n" `B.isPrefixOf` BU.unsafeDrop (i + 1) s = Just (0x0A, i + 2)
        | otherwise = Just (0x0A, i + 1)
      where
        w = BU.unsafeIndex s i

{- | The next token and the input after it, or 'Nothing' at the end of the
input. A tag that the input ends in is dropped.

After the end tag of an 'EscapableText', 'RawText' or 'ScriptText', go on
with 'Markup'.
-}
nextToken :: Mode -> B.ByteString -> Maybe (Token, B.ByteString)
nextToken mode s = case mode of
    Markup -> markup False s
    ForeignMarkup -> markup True s
    EscapableText n -> textUntil (decodeRefs InText) (maybe B.length endTagOf n)
    RawText n -> textUntil id (maybe B.length endTagOf n)
    ScriptText n -> textUntil id (maybe B.length scriptEnd n)
    PlainText -> textUntil id B.length
  where
    textUntil decode end
        | B.null s = Nothing
        | i == 0 = tag EndOfElement (B.drop 2 s)
        | otherwise = Just (Text (decode (replaceNul (BU.unsafeTake i s))), BU.unsafeDrop i s)
      where
        i = end s

--------------------------------------------------------------------------------
-- Markup

-- | What a @<@ turns out to be.
data Opening
    = -- | Text like any other.
      NoMarkup
    | -- | Text, and the input after it, in place of what was there.
      Replaced B.ByteString B.ByteString
    | -- | A token, unless the input ends in it, and the input after it.
      Opens (Maybe (Token, B.ByteString))

-- | In content, with or without CDATA sections.
markup :: Bool -> B.ByteString -> Maybe (Token, B.ByteString)
markup cdata = go []
  where
    -- with the text before the input, in non-empty pieces, in reverse
    go pieces s = find 0
      where
        find from = case B.elemIndex 0x3C (BU.unsafeDrop from s) of
            Nothing -> text s B.empty
            Just k ->
                let i = from + k
                 in case opening cdata (BU.unsafeDrop (i + 1) s) of
                        NoMarkup -> find (i + 1)
                        Replaced t rest -> go (filter (not . B.null) [t, upTo i] ++ pieces) rest
                        Opens token
                            | i == 0 && null pieces -> token
                            | otherwise -> text (BU.unsafeTake i s) (BU.unsafeDrop i s)
        upTo i = decodeRefs InText (BU.unsafeTake i s)
        text t rest = case B.concat (reverse (decodeRefs InText t : pieces)) of
            x
                | B.null x -> Nothing
                | otherwise -> Just (Text x, rest)

-- | After a @<@.
opening :: Bool -> B.ByteString -> Opening
opening cdata s = case BC.uncons s of
    Just (c, rest)
        | isLetter c -> Opens (tag StartOfElement s)
        | c == '/' -> case BC.uncons rest of
            Just (d, rest')
                | isLetter d -> Opens (tag EndOfElement rest)
                | d == '>' -> Replaced B.empty rest'
                | otherwise -> Opens (Just (bogusComment rest))
            Nothing -> NoMarkup
        | c == '!' -> declaration rest
        | c == '?' -> Opens (instruction s)
    _ -> NoMarkup
  where
    declaration t
        | Just body <- B.stripPrefix "--" t = Opens (Just (comment body))
        | Just body <- stripPrefixCI "doctype" t = Opens (Just (doctype body))
        | cdata, Just body <- B.stripPrefix "[CDATA[" t =
            let (x, end) = B.breakSubstring "]]>" body in Replaced x (B.drop 3 end)
        | otherwise = Opens (Just (bogusComment t))

-- | What is no proper comment, but ends up as one: everything up to a @>@.
bogusComment :: B.ByteString -> (Token, B.ByteString)
bogusComment s = (Comment (replaceNul t), B.drop 1 rest)
  where
    (t, rest) = B.break (== 0x3E) s

{- | At the @?@ of a processing instruction. 'Nothing' if the input ends in it.
Without a proper target it is a comment.
-}
instruction :: B.ByteString -> Maybe (Token, B.ByteString)
instruction s
    | not startsTarget || not (B.null rest || endsTarget) || reserved = Just (bogusComment s)
    | otherwise = do
        i <- B.elemIndex 0x3E rest
        let x = skipSpaces (BU.unsafeTake i rest)
        pure (Instruction target (fromMaybe x (B.stripSuffix "?" x)), BU.unsafeDrop (i + 1) rest)
  where
    (target, rest) = BC.span isTargetChar (B.drop 1 s)
    isTargetChar c = isLetter c || isDigit c || c == '-' || c == '_'
    startsTarget = B.null rest && B.null target || BC.any (\c -> isLetter c || c == '_') (B.take 1 target)
    endsTarget = B.any (\w -> isSpace w || w == 0x3F || w == 0x3E) (B.take 1 rest)
    reserved = endsTarget && BC.map lower target `elem` ["xml", "xml-stylesheet"]

-- | After a @\<!--@. The comment ends at @-->@ or @--!>@, or with the input.
comment :: B.ByteString -> (Token, B.ByteString)
comment s
    | Just rest <- B.stripPrefix ">" s = (Comment B.empty, rest)
    | Just rest <- B.stripPrefix "->" s = (Comment B.empty, rest)
    | otherwise = go 0
  where
    go from = case B.elemIndex 0x3E (BU.unsafeDrop from s) of
        Nothing -> (body (withoutEnd s), B.empty)
        Just k
            | B.length x < i -> (body x, BU.unsafeDrop (i + 1) s)
            | otherwise -> go (i + 1)
          where
            i = from + k
            x = withoutDashes (BU.unsafeTake i s)
    body = Comment . replaceNul
    withoutDashes t = fromMaybe t (B.stripSuffix "--" t <|> B.stripSuffix "--!" t)
    -- where the input ends, one dash can be the start of the end too
    withoutEnd t
        | B.length x < B.length t = x
        | otherwise = fromMaybe t (B.stripSuffix "-" t)
      where
        x = withoutDashes t

--------------------------------------------------------------------------------
-- Tags

data TagKind = StartOfElement | EndOfElement

-- | At the name of a tag. 'Nothing' if the input ends in the tag.
tag :: TagKind -> B.ByteString -> Maybe (Token, B.ByteString)
tag kind s = do
    let (n, afterName) = B.break (\w -> isSpace w || w == 0x2F || w == 0x3E) s
    (attrs, selfClosing, rest) <- attributes [] afterName
    let !n' = fixName n
    pure case kind of
        StartOfElement -> (StartTag n' (withoutRepeats (reverse attrs)) selfClosing, rest)
        EndOfElement -> (EndTag n', rest)

{- | The attributes of a tag, in reverse, whether it ends in @/>@, and the
input after it.
-}
attributes :: [Attribute] -> B.ByteString -> Maybe ([Attribute], Bool, B.ByteString)
attributes acc s0 = do
    let s = skipSpaces s0
    (c, rest) <- BC.uncons s
    case c of
        '>' -> Just (acc, False, rest)
        '/'
            | Just rest' <- B.stripPrefix ">" rest -> Just (acc, True, rest')
            | otherwise -> attributes acc rest
        _ -> do
            -- a '=' where a name should start is the start of the name
            let len = fromMaybe (B.length rest) (B.findIndex endsName rest) + 1
                n = fixName (BU.unsafeTake len s)
                afterName = skipSpaces (BU.unsafeDrop len s)
            (v, rest') <- maybe (Just (B.empty, afterName)) value (B.stripPrefix "=" afterName)
            attributes (Attribute n v : acc) rest'
  where
    endsName w = isSpace w || w == 0x2F || w == 0x3D || w == 0x3E

-- | The value of an attribute, after the @=@, and the input after it.
value :: B.ByteString -> Maybe (B.ByteString, B.ByteString)
value s0 = do
    let s = skipSpaces s0
    (q, rest) <- B.uncons s
    if q == 0x22 || q == 0x27
        then do
            i <- B.elemIndex q rest
            pure (decoded (BU.unsafeTake i rest), BU.unsafeDrop (i + 1) rest)
        else do
            let (v, rest') = B.break (\w -> isSpace w || w == 0x3E) s
            pure (decoded v, rest')
  where
    decoded = decodeRefs InAttribute . replaceNul

-- | Only the first of the attributes with the same name.
withoutRepeats :: [Attribute] -> [Attribute]
withoutRepeats = \case
    [] -> []
    [a] -> [a]
    as
        | null (drop 12 as) -> pairwise as
        | otherwise -> throughSet S.empty as
  where
    pairwise [] = []
    pairwise (a : as) = a : pairwise (filter ((/= attrName a) . attrName) as)
    -- so that a tag with very many attributes takes no quadratic time
    throughSet _ [] = []
    throughSet seen (a : as)
        | attrName a `S.member` seen = throughSet seen as
        | otherwise = a : throughSet (S.insert (attrName a) seen) as

--------------------------------------------------------------------------------
-- The end of elements that contain only text

{- | Where the end tag of this element is, or the end of the input. An end tag
of any other name is text.
-}
endTagOf :: B.ByteString -> B.ByteString -> Int
endTagOf n s = go 0
  where
    go from = case B.elemIndex 0x3C (BU.unsafeDrop from s) of
        Nothing -> B.length s
        Just k
            | isEndTag n (BU.unsafeDrop (i + 1) s) -> i
            | otherwise -> go (i + 1)
          where
            i = from + k

-- | After a @<@: whether this is the end tag of an element.
isEndTag :: B.ByteString -> B.ByteString -> Bool
isEndTag n s = maybe False (startsWithName n) (B.stripPrefix "/" s)

-- | Whether the input starts with this name, in any case, and it ends there.
startsWithName :: B.ByteString -> B.ByteString -> Bool
startsWithName n s = case B.uncons =<< stripPrefixCI n s of
    Just (w, _) -> isSpace w || w == 0x2F || w == 0x3E
    Nothing -> False

{- | Where the end tag of this script element is, or the end of the input. In what looks
like a comment, a script start tag makes the next end tag part of the text:

> <script> <!-- document.write("<script></script>") --> </script>
-}
scriptEnd :: B.ByteString -> B.ByteString -> Int
scriptEnd n s = plain 0
  where
    len = B.length s
    at i = BU.unsafeIndex s i
    after i = BU.unsafeDrop i s

    plain from = case B.elemIndex 0x3C (after from) of
        Nothing -> len
        Just k
            | isEndTag n (after (i + 1)) -> i
            -- the dashes can also be those of the end: <!-->
            | "!--" `B.isPrefixOf` after (i + 1) -> commented False (i + 2)
            | otherwise -> plain (i + 1)
          where
            i = from + k

    -- in a comment, and in a script element in it or not
    commented inner i
        | i >= len = len
        | at i == 0x2D, "->" `B.isPrefixOf` after (i + 1) = plain (i + 3)
        | at i /= 0x3C = commented inner (i + 1)
        | inner = commented (not (isEndTag "script" (after (i + 1)))) (i + 1)
        | isEndTag n (after (i + 1)) = i
        | otherwise = commented (startsWithName "script" (after (i + 1))) (i + 1)

--------------------------------------------------------------------------------
-- Doctypes

-- | After @\<!DOCTYPE@.
doctype :: B.ByteString -> (Token, B.ByteString)
doctype s0
    | B.null n = end (DoctypeToken Nothing Nothing Nothing True) afterName
    | Just s <- stripPrefixCI "public" afterName = case quoted (skipSpaces s) of
        NoQuote rest -> end named{doctypeForceQuirks = True} rest
        Unclosed x rest -> end named{doctypePublic = Just x, doctypeForceQuirks = True} rest
        Quoted x rest -> system False named{doctypePublic = Just x} (skipSpaces rest)
    | Just s <- stripPrefixCI "system" afterName = system True named (skipSpaces s)
    | otherwise = end named{doctypeForceQuirks = not (atEnd afterName)} afterName
  where
    (n, rest0) = B.break (\w -> isSpace w || w == 0x3E) (skipSpaces s0)
    afterName = skipSpaces rest0
    named = DoctypeToken (Just (fixName n)) Nothing Nothing False

    -- the system identifier, which is required or not
    system required d s = case quoted s of
        NoQuote rest -> end d{doctypeForceQuirks = required || not (atEnd rest)} rest
        Unclosed x rest -> end d{doctypeSystem = Just x, doctypeForceQuirks = True} rest
        -- what follows it is ignored
        Quoted x rest -> end d{doctypeSystem = Just x} rest

    atEnd = B.isPrefixOf ">"
    -- skip to the end; if that is the end of the input, it is malformed
    end d s =
        let rest = B.dropWhile (/= 0x3E) s
         in (Doctype d{doctypeForceQuirks = doctypeForceQuirks d || B.null (skipSpaces s)}, B.drop 1 rest)

data Quoted
    = NoQuote B.ByteString
    | -- | ended by a @>@, which is still there, or by the end of the input
      Unclosed B.ByteString B.ByteString
    | Quoted B.ByteString B.ByteString

quoted :: B.ByteString -> Quoted
quoted s = case B.uncons s of
    Just (q, rest)
        | q == 0x22 || q == 0x27 ->
            let (x, end) = B.break (\w -> w == q || w == 0x3E) rest
             in if B.singleton q `B.isPrefixOf` end
                    then Quoted (replaceNul x) (B.drop 1 end)
                    else Unclosed (replaceNul x) end
    _ -> NoQuote s

--------------------------------------------------------------------------------
-- Characters

-- | White space in markup. There is no CR: see 'preprocess'.
isSpace :: Word8 -> Bool
isSpace w = w == 0x20 || w == 0x0A || w == 0x09 || w == 0x0C
{-# INLINE isSpace #-}

skipSpaces :: B.ByteString -> B.ByteString
skipSpaces = B.dropWhile isSpace
{-# INLINE skipSpaces #-}

isLetter :: Char -> Bool
isLetter c = isAsciiLower c || isAsciiUpper c

-- | The name of a tag, attribute or doctype: in lower case, without U+0000.
fixName :: B.ByteString -> B.ByteString
fixName n
    | BC.any (\c -> isAsciiUpper c || c == '\0') n = replaceNul (BC.map lower n)
    | otherwise = n

-- | HTML ignores the case of ASCII letters only.
lower :: Char -> Char
lower c = if isAsciiUpper c then toLower c else c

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
