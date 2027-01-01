{-# LANGUAGE MultiWayIf #-}

{- | The tokenizer stage of the HTML standard, as a parser on top of
flatparse. It serves the tokenizer and the tree builder, which differ in what
they make of a tag: this stops after the name, and 'attributesWith' goes on
from there. It never fails.
-}
module Text.HTML.Fast.Internal.Lexer (
    Mode (..),
    DoctypeToken (..),
    Lexeme (..),
    lexeme,

    -- * Tags
    Attributes (..),
    attributesWith,
    Raw (..),
    rawName,
    rawValue,
) where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Control.Monad (unless, when)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import FlatParse.Stateful (ParserT, withByteString)
import GHC.Generics (Generic)

import Text.HTML.Fast.Internal.CharRef
import Text.HTML.Fast.Internal.Chars
import Text.HTML.Fast.Internal.Scan

-- | For any state, environment and error, none of which it uses.
type P a = forall st r e. ParserT st r e a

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

data DoctypeToken = DoctypeToken
    { doctypeName :: !(Maybe B.ByteString)
    , doctypePublic :: !(Maybe B.ByteString)
    , doctypeSystem :: !(Maybe B.ByteString)
    , doctypeForceQuirks :: !Bool
    -- ^ The doctype is malformed, and puts a browser in quirks mode.
    }
    deriving (Eq, Show, Generic, NFData)

data Lexeme
    = -- | the name of a start tag; its attributes come next
      StartOf !Raw
    | -- | the same for an end tag, which can have attributes too
      EndOf !Raw
    | -- | all of the text up to the next markup, never empty
      Characters !B.ByteString
    | CommentOf !B.ByteString
    | InstructionOf !B.ByteString !B.ByteString
    | DoctypeOf !DoctypeToken
    | -- | nothing but, perhaps, markup that the input ends in
      InputEnd

-- | A string as it is in the input, and whether something in it has to change.
data Raw = Raw !Bool !B.ByteString

-- | The name of a tag or attribute.
rawName :: Raw -> B.ByteString
rawName (Raw odd' n) = if odd' then fixName n else n
{-# INLINE rawName #-}

-- | The value of an attribute.
rawValue :: Raw -> B.ByteString
rawValue (Raw odd' v) = if odd' then decodeRefs InAttribute (replaceNul v) else v
{-# INLINE rawValue #-}

lexeme :: Mode -> P Lexeme
lexeme = \case
    Markup -> content False
    ForeignMarkup -> content True
    EscapableText n -> onlyText (decodeRefs InText) (maybe skipToEnd skipToEndTag n)
    RawText n -> onlyText id (maybe skipToEnd skipToEndTag n)
    ScriptText n -> onlyText id (maybe skipToEnd skipScript n)
    PlainText -> onlyText id skipToEnd

--------------------------------------------------------------------------------
-- Looking ahead

-- | Whether the input goes on with this name, in any case, and it ends there.
isName :: Int -> B.ByteString -> P Bool
isName from n = do
    same <- isNextCI from n
    c <- peekByteAt (from + B.length n)
    pure (same && c >= 0 && endsTagName (fromIntegral c))

-- | At a @<@: whether this is the end tag of an element with this name.
isEndTag :: B.ByteString -> P Bool
isEndTag n = do
    c <- peekByteAt 1
    if c == 0x2F then isName 2 n else pure False

isLetterCode :: Int -> Bool
isLetterCode c = c >= 0x61 && c <= 0x7A || c >= 0x41 && c <= 0x5A

-- | Upper case letters and U+0000 change in a name.
isOddInName :: Word8 -> Bool
isOddInName w = w - 0x41 < 26 || w == 0
{-# INLINE isOddInName #-}

endsTagName :: Word8 -> Bool
endsTagName w = w <= 0x3E && (w == 0x3E || w == 0x2F || isSpace w)
{-# INLINE endsTagName #-}

skipToEnd :: P ()
skipToEnd = skipWhile (const True)

-- | What this skips.
sliceOf :: ParserT st r e a -> ParserT st r e B.ByteString
sliceOf p = withByteString p \_ s -> pure s
{-# INLINE sliceOf #-}

spaces :: P ()
spaces = skipWhile isSpace

--------------------------------------------------------------------------------
-- Markup

-- | What a @<@ turns out to be.
data Opening
    = -- | text like any other
      NoMarkup
    | -- | @\</>@, which is ignored
      Nameless
    | CData
    | StartTag
    | EndTag
    | -- | @\</@ and something else
      BogusEndTag
    | -- | @\<!@
      Declaration
    | -- | @\<?@
      Question

-- | At a @<@, in content with or without CDATA sections.
opening :: Bool -> P Opening
opening cdata = do
    c <- peekByteAt 1
    if
        | isLetterCode c -> pure StartTag
        | c == 0x2F -> do
            d <- peekByteAt 2
            pure if
                | isLetterCode d -> EndTag
                | d == 0x3E -> Nameless
                | d < 0 -> NoMarkup
                | otherwise -> BogusEndTag
        | c == 0x21 -> do
            section <- if cdata then isNext 2 "[CDATA[" else pure False
            pure (if section then CData else Declaration)
        | c == 0x3F -> pure Question
        | otherwise -> pure NoMarkup
{-# INLINE opening #-}

content :: Bool -> P Lexeme
content cdata = do
    c <- peekByte
    -- most of the time markup comes right after other markup
    if c /= 0x3C
        then go []
        else
            opening cdata >>= \case
                NoMarkup -> go []
                Nameless -> go []
                CData -> go []
                start -> markup start
  where
    -- with the text before the input, in non-empty pieces, in reverse
    go :: [B.ByteString] -> P Lexeme
    go pieces = withByteString (text False) \(TextEnd refs end) t0 -> do
        let t = if refs then decodeRefs InText t0 else t0
            pieces' = if B.null t then pieces else t : pieces
        case end of
            Nameless -> skipBytes 3 >> go pieces'
            CData -> do
                skipBytes 9
                x <- sliceOf skipSection
                skipBytes 3
                go (if B.null x then pieces' else x : pieces')
            _ -> case pieces' of
                [] -> markup end
                [x] -> pure (Characters x)
                _ -> pure (Characters (B.concat (reverse pieces')))

    text :: Bool -> P TextEnd
    text !refs = do
        skipToEither 0x3C 0x26
        c <- peekByte
        if
            | c < 0 -> pure (TextEnd refs NoMarkup)
            | c == 0x26 -> skipBytes 1 >> text True
            | otherwise ->
                opening cdata >>= \case
                    NoMarkup -> skipBytes 1 >> text refs
                    end -> pure (TextEnd refs end)

    skipSection :: P ()
    skipSection = do
        skipTo 0x5D
        c <- peekByte
        end <- isNext 0 "]]>"
        unless (c < 0 || end) (skipBytes 1 >> skipSection)

{- | Whether there was a @&@ in the text, and what comes after it, which is
'NoMarkup' at the end of the input.
-}
data TextEnd = TextEnd !Bool !Opening

-- | At the @<@ of markup.
markup :: Opening -> P Lexeme
markup = \case
    StartTag -> skipBytes 1 >> StartOf <$> tagNameHere
    EndTag -> skipBytes 2 >> EndOf <$> tagNameHere
    BogusEndTag -> skipBytes 2 >> bogusComment
    Question -> skipBytes 1 >> instruction
    Declaration -> do
        skipBytes 2
        dashes <- isNext 0 "--"
        isDoctype <- isNextCI 0 "doctype"
        if
            | dashes -> skipBytes 2 >> comment
            | isDoctype -> skipBytes 7 >> doctype
            | otherwise -> bogusComment
    _ -> pure InputEnd
  where
    tagNameHere :: P Raw
    tagNameHere = withByteString (skipNoting endsTagName isOddInName) \odd' n -> pure (Raw odd' n)
{-# INLINE markup #-}

-- | What is no proper comment, but ends up as one: everything up to a @>@.
bogusComment :: P Lexeme
bogusComment = do
    t <- sliceOf (skipTo 0x3E)
    skipBytes 1
    pure (CommentOf (replaceNul t))

{- | At the @?@ of a processing instruction. It is dropped if the input ends in
it. Without a proper target it is a comment.
-}
instruction :: P Lexeme
instruction = do
    start <- sliceOf (skipBytes 1 >> skipWhile isTargetChar)
    c <- peekByte
    let target = B.drop 1 start
        atEnd = c < 0
        startsTarget = atEnd && B.null target || BC.any (\x -> isLetter x || x == '_') (B.take 1 target)
        endsTarget = not atEnd && (let w = fromIntegral c in isSpace w || w == 0x3F || w == 0x3E)
        reserved = endsTarget && lowerCase target `elem` ["xml", "xml-stylesheet"]
    if not startsTarget || not (atEnd || endsTarget) || reserved
        then skipBytes (negate (B.length start)) >> bogusComment
        else do
            x <- skipSpaces <$> sliceOf (skipTo 0x3E)
            end <- peekByte
            skipBytes 1
            pure (if end < 0 then InputEnd else InstructionOf target (fromMaybe x (B.stripSuffix "?" x)))
  where
    isTargetChar w = isLetterCode (fromIntegral w) || w - 0x30 < 10 || w == 0x2D || w == 0x5F

-- | After a @\<!--@. The comment ends at @-->@ or @--!>@, or with the input.
comment :: P Lexeme
comment = do
    short <- isNext 0 ">"
    short' <- isNext 0 "->"
    if
        | short -> skipBytes 1 >> pure (CommentOf B.empty)
        | short' -> skipBytes 2 >> pure (CommentOf B.empty)
        | otherwise -> withByteString body \end t -> do
            skipBytes end
            pure (CommentOf (replaceNul (if end == 0 then withoutEnd t else t)))
  where
    -- the length of its end, or 0 at the end of the input
    body :: P Int
    body = do
        skipTo 0x2D
        c <- peekByte
        plain <- isNext 0 "-->"
        odd' <- isNext 0 "--!>"
        if
            | c < 0 -> pure 0
            | plain -> pure 3
            | odd' -> pure 4
            | otherwise -> skipBytes 1 >> body
    -- there, part of an end is not in the comment either
    withoutEnd t = fromMaybe t (B.stripSuffix "--!" t <|> B.stripSuffix "--" t <|> B.stripSuffix "-" t)

--------------------------------------------------------------------------------
-- Attributes

data Attributes a
    = -- | with whether the tag ends in @/>@
      Attributes !a !Bool
    | -- | the input ends in the tag, which is then dropped
      Unfinished

-- | The attributes of a tag, after its name, up to and including the end of the tag.
attributesWith :: (a -> Raw -> Raw -> ParserT st r e a) -> a -> ParserT st r e (Attributes a)
attributesWith add = go
  where
    go !acc = do
        skipWhile isSpace
        c <- peekByte
        if
            | c == 0x3E -> skipBytes 1 >> pure (Attributes acc False)
            | c == 0x2F -> do
                d <- peekByteAt 1
                if d == 0x3E then skipBytes 2 >> pure (Attributes acc True) else skipBytes 1 >> go acc
            | c < 0 -> pure Unfinished
            | otherwise ->
                -- a '=' where a name should start is the start of the name
                withByteString (attributeName (c == 0x3D)) \odd' n -> do
                    skipWhile isSpace
                    e <- peekByte
                    if e /= 0x3D
                        then add acc (Raw odd' n) (Raw False B.empty) >>= go
                        else do
                            skipBytes 1 >> skipWhile isSpace
                            q <- peekByte
                            if q == 0x22 || q == 0x27
                                then do
                                    skipBytes 1
                                    withByteString (skipNoting (== fromIntegral q) isOddInValue) \oddValue v -> do
                                        end <- peekByte
                                        skipBytes 1
                                        if end < 0 then pure Unfinished else add acc (Raw odd' n) (Raw oddValue v) >>= go
                                else do
                                    withByteString (skipNoting (\w -> w == 0x3E || isSpace w) isOddInValue) \oddValue v -> do
                                        end <- peekByte
                                        if end < 0 then pure Unfinished else add acc (Raw odd' n) (Raw oddValue v) >>= go
    attributeName equals = when equals (skipBytes 1) >> skipNoting (\w -> w <= 0x3E && (w == 0x3D || endsTagName w)) isOddInName
    isOddInValue w = w == 0x26 || w == 0
{-# INLINE attributesWith #-}

--------------------------------------------------------------------------------
-- Elements that contain only text

-- | Text up to an end tag, or that end tag.
onlyText :: (B.ByteString -> B.ByteString) -> ParserT st r e () -> ParserT st r e Lexeme
onlyText decode skip = do
    t <- sliceOf skip
    if B.null t
        then peekByte >>= \c -> markup (if c < 0 then NoMarkup else EndTag)
        else pure (Characters (decode (replaceNul t)))

-- | To the end tag of this element. An end tag of any other name is text.
skipToEndTag :: B.ByteString -> ParserT st r e ()
skipToEndTag n = go
  where
    go = do
        skipTo 0x3C
        c <- peekByte
        end <- isEndTag n
        unless (c < 0 || end) (skipBytes 1 >> go)

{- | To the end tag of this script element. In what looks like a comment, a
script start tag makes the next end tag part of the text:

> <script> <!-- document.write("<script></script>") --> </script>
-}
skipScript :: B.ByteString -> ParserT st r e ()
skipScript n = plain
  where
    plain :: P ()
    plain = do
        skipTo 0x3C
        c <- peekByte
        end <- isEndTag n
        unless (c < 0 || end) do
            -- the dashes can also be those of the end: <!-->
            commentStarts <- isNext 1 "!--"
            if commentStarts then skipBytes 2 >> commented False else skipBytes 1 >> plain

    -- in a comment, and in a script element in it or not
    commented :: Bool -> P ()
    commented inner = do
        skipToEither 0x2D 0x3C
        c <- peekByte
        if
            | c < 0 -> pure ()
            | c == 0x2D -> do
                commentEnds <- isNext 1 "->"
                if commentEnds then skipBytes 3 >> plain else skipBytes 1 >> commented inner
            | inner -> do
                end <- isEndTag "script"
                skipBytes 1 >> commented (not end)
            | otherwise -> do
                end <- isEndTag n
                start <- isName 1 "script"
                unless end (skipBytes 1 >> commented start)

--------------------------------------------------------------------------------
-- Doctypes

-- | After @\<!DOCTYPE@.
doctype :: P Lexeme
doctype = do
    spaces
    n <- sliceOf (skipWhile \w -> not (isSpace w || w == 0x3E))
    spaces
    isPublic <- isNextCI 0 "public"
    isSystem <- isNextCI 0 "system"
    let named = DoctypeToken (Just (fixName n)) Nothing Nothing False
    if
        | B.null n -> end (DoctypeToken Nothing Nothing Nothing True)
        | isPublic -> do
            skipBytes 6 >> spaces
            quotedId >>= \case
                NoQuote -> end named{doctypeForceQuirks = True}
                Unclosed x -> end named{doctypePublic = Just x, doctypeForceQuirks = True}
                Quoted x -> spaces >> system False named{doctypePublic = Just x}
        | isSystem -> skipBytes 6 >> spaces >> system True named
        | otherwise -> atEnd >>= \e -> end named{doctypeForceQuirks = not e}
  where
    -- the system identifier, which is required or not
    system :: Bool -> DoctypeToken -> P Lexeme
    system required d =
        quotedId >>= \case
            NoQuote -> atEnd >>= \e -> end d{doctypeForceQuirks = required || not e}
            Unclosed x -> end d{doctypeSystem = Just x, doctypeForceQuirks = True}
            -- what follows it is ignored
            Quoted x -> end d{doctypeSystem = Just x}

    atEnd :: P Bool
    atEnd = (== 0x3E) <$> peekByte

    -- skip to the end; if that is the end of the input, it is malformed
    end :: DoctypeToken -> P Lexeme
    end d = do
        spaces
        c <- peekByte
        skipTo 0x3E
        skipBytes 1
        pure (DoctypeOf d{doctypeForceQuirks = doctypeForceQuirks d || c < 0})

data Quoted
    = NoQuote
    | -- | ended by a @>@, which comes next, or by the end of the input
      Unclosed B.ByteString
    | Quoted B.ByteString

quotedId :: P Quoted
quotedId = do
    q <- peekByte
    if q /= 0x22 && q /= 0x27
        then pure NoQuote
        else do
            skipBytes 1
            x <- sliceOf (skipToEither (fromIntegral q) 0x3E)
            c <- peekByte
            if c == q then skipBytes 1 >> pure (Quoted (replaceNul x)) else pure (Unclosed (replaceNul x))
