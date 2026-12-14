{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE TemplateHaskell #-}

{- | The lexical machinery shared by the three front ends (the DOM in
"Text.XML.Fast.Parser", the compact DOM in "Text.XML.Fast.Compact" and the
fold in "Text.XML.Fast.SAX"): names, character data, comments, CDATA,
processing instructions, references, attribute values, start and end
tags, and quoted literals. Each front end has its own content loop, built
from these pieces.

The parser type and entity bookkeeping are in
"Text.XML.Fast.Internal.Monad" (re-exported from here), the prolog and
document framing in "Text.XML.Fast.Internal.Prolog", and the document
type declaration in "Text.XML.Fast.Internal.DTD".
-}
module Text.XML.Fast.Internal.Lexer (
    -- * Parser type (from "Text.XML.Fast.Internal.Monad")
    P,
    PErr (..),
    Env (..),
    Entity (..),
    AttDef (..),
    AttList (..),
    emptyAttList,
    addAttDef,
    initialEnv,
    failAt,
    runTop,
    mkError,

    -- * Lexical
    name,
    charData,
    countExpansion,
    checkEF,
    skipSpaces,
    peekByte,
    peekByteAt,
    skipBytes,
    lineEnd,

    -- * Markup
    comment,
    cdataSection,
    instruction,
    Ref (..),
    reference,
    predefined,
    encodeChar,
    utf8Length,
    withEntityText,
    enterEntity,
    entityEnd,
    entityResult,
    lookupGeneral,
    startTagAttrs,
    startTagWith,
    startTagEnd,
    smallAttrLimit,
    firstRepeated,
    endTag,
    endTagTail,
    Markup (..),
    markupKind,

    -- * For the DTD and prolog
    expect,
    requireSpace,
    space1,
    illegalChar,
    nmtoken,
    charRef,
    attValue,
    collapseSpaces,
    quoted,
    quotedRaw,
) where

import Control.Monad (unless, when)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (ord, toLower)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, smallArrayFromList)
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Data.Word (Word8)
import FlatParse.Stateful hiding (Parser)
import FlatParse.Stateful qualified as FP

import Text.XML.Fast.Internal.Monad
import Text.XML.Fast.Internal.Prim
import Text.XML.Fast.Internal.Tables
import Text.XML.Fast.Types

--------------------------------------------------------------------------------
-- Lexical

isSpaceB :: Int -> Bool
isSpaceB c = c == 0x20 || c == 0x0A || c == 0x09 || c == 0x0D
{-# INLINE isSpaceB #-}

requireSpace :: P ()
requireSpace = do
    c <- peekByte
    if isSpaceB c then skipSpaces else failAt "expected whitespace"

-- | One or more spaces, failing (backtrackably) otherwise.
space1 :: P ()
space1 = do
    c <- peekByte
    if isSpaceB c then skipSpaces else failed
{-# INLINE space1 #-}

-- | An XML Name.
name :: P B.ByteString
name = do
    c <- peekByte
    if c >= 0 && c < 0x80
        then
            if byteClass (fromIntegral c) .&. cNameStart /= 0
                then byteStringOf (skipBytes 1 >> skipNameChars)
                else failAt "expected a name"
        else
            if c < 0
                then failAt "expected a name, found end of input"
                else byteStringOf do
                    ch <- anyChar
                    unless (isNameStartCode (ord ch)) (failAt ("character " ++ show ch ++ " cannot start a name"))
                    skipNameChars
{-# INLINE name #-}

-- | An Nmtoken (one or more NameChars).
nmtoken :: P B.ByteString
nmtoken = do
    t <- byteStringOf skipNameChars
    when (B.null t) (failAt "expected a name token")
    pure t

{- | Called when positioned at a 0xEF byte: reject U+FFFE and U+FFFF, otherwise
skip the three-byte sequence.
-}
checkEF :: P ()
checkEF = do
    a <- peekByteAt 1
    b <- peekByteAt 2
    if a == 0xBF && (b == 0xBE || b == 0xBF)
        then failAt "illegal character (U+FFFE / U+FFFF)"
        else skipBytes 3

-- | A run of raw character data (see 'scanCharData').
charData :: P B.ByteString
charData = byteStringOf scanCharData
{-# INLINE charData #-}

{- | Scan raw character data. Stops at @<@, @&@, CR, an illegal character or
the end of input. Rejects @]]>@.
-}
scanCharData :: P ()
scanCharData = do
    skipCharData
    c <- peekByte
    case c of
        0x5D -> do
            a <- peekByteAt 1
            b <- peekByteAt 2
            if a == 0x5D && b == 0x3E
                then failAt "']]>' is not allowed in character data"
                else skipBytes 1 >> scanCharData
        0xEF -> checkEF >> scanCharData
        _ -> pure ()

illegalChar :: Int -> P a
illegalChar c
    | c < 0 = failAt "unexpected end of input"
    | otherwise = failAt ("illegal character U+" ++ hex c)
  where
    hex n = let s = showHex' n in replicate (4 - length s) '0' ++ s
    showHex' 0 = "0"
    showHex' n = go n ""
      where
        go 0 acc = acc
        go k acc = go (k `div` 16) ("0123456789ABCDEF" !! (k `mod` 16) : acc)

{- | A delimited body (comment, PI data, CDATA) with line-ending
normalisation. @check@ is called at a stop byte from the class mask that is
not CR, EF or a control character; it returns the terminator length if the
terminator starts here, or skips the byte and returns 0.
-}
delimited :: P () -> String -> (Int -> P Int) -> P B.ByteString
delimited skipBody what check = go []
  where
    go acc = do
        chunk <- byteStringOf scan
        c <- peekByte
        if c == 0x0D
            then do
                lf <- lineEnd
                go (encodeChar lf : chunk : acc)
            else do
                k <- check c
                skipBytes k
                pure $! case acc of
                    [] -> chunk
                    _ -> B.concat (reverse (chunk : acc))
    scan = do
        skipBody
        c <- peekByte
        case c of
            -1 -> failAt ("unterminated " ++ what)
            0x0D -> pure ()
            0xEF -> checkEF >> scan
            _
                | c < 0x20 -> illegalChar c
                | otherwise -> do
                    k <- check c
                    if k == 0 then scan else pure ()
{-# INLINE delimited #-}

-- | After @<!--@.
comment :: P B.ByteString
comment = delimited skipComment "comment" \_ -> do
    a <- peekByteAt 1
    if a == 0x2D
        then do
            b <- peekByteAt 2
            if b == 0x3E then pure 3 else failAt "'--' is not allowed inside a comment"
        else skipBytes 1 >> pure 0

-- | After @<![CDATA[@.
cdataSection :: P B.ByteString
cdataSection = delimited skipCData "CDATA section" \_ -> do
    a <- peekByteAt 1
    b <- peekByteAt 2
    if a == 0x5D && b == 0x3E then pure 3 else skipBytes 1 >> pure 0

-- | After @<?@.
instruction :: P Instruction
instruction = do
    target <- name
    when (B.length target == 3 && BC.map toLower target == "xml") $
        failAt "the XML declaration is only allowed at the very start of the document"
    c <- peekByte
    if isSpaceB c
        then do
            skipSpaces
            body <- delimited skipPI "processing instruction" \_ -> do
                a <- peekByteAt 1
                if a == 0x3E then pure 2 else skipBytes 1 >> pure 0
            pure (Instruction target body)
        else do
            expect $(string "?>") "'?>' or whitespace after processing instruction target"
            pure (Instruction target B.empty)

-- | What follows a @<@ in content.
data Markup = MStartTag | MEndTag | MComment | MCData | MPI

-- | Classify and consume the markup opener at the current @<@.
markupKind :: P Markup
markupKind = do
    c <- peekByteAt 1
    case c of
        0x2F -> skipBytes 2 >> pure MEndTag
        0x3F -> skipBytes 2 >> pure MPI
        0x21 ->
            ($(string "<!--") >> pure MComment)
                <|> ($(string "<![CDATA[") >> pure MCData)
                <|> failAt "expected '<!--' or '<![CDATA['"
        _ -> skipBytes 1 >> pure MStartTag
{-# INLINE markupKind #-}

--------------------------------------------------------------------------------
-- References

{- | A reference in content or an attribute value: a character (from a
character reference or one of the five predefined entities) or the name of
a general entity.
-}
data Ref = RefCode {-# UNPACK #-} Int | RefEntity B.ByteString

{- | At @&@. The predefined entities are matched as complete literals, without
the general name scanner.
-}
reference :: P Ref
reference = do
    skipBytes 1
    c <- peekByte
    case c of
        0x23 -> skipBytes 1 >> RefCode <$> charRef
        0x61 -> do
            b1 <- peekByteAt 1
            b2 <- peekByteAt 2
            b3 <- peekByteAt 3
            if b1 == 0x6D && b2 == 0x70 && b3 == 0x3B
                then skipBytes 4 >> pure (RefCode 0x26)
                else
                    if b1 == 0x70 && b2 == 0x6F && b3 == 0x73
                        then do
                            b4 <- peekByteAt 4
                            if b4 == 0x3B then skipBytes 5 >> pure (RefCode 0x27) else named
                        else named
        0x6C -> lit2 0x74 0x3C
        0x67 -> lit2 0x74 0x3E
        0x71 -> do
            b1 <- peekByteAt 1
            b2 <- peekByteAt 2
            b3 <- peekByteAt 3
            b4 <- peekByteAt 4
            if b1 == 0x75 && b2 == 0x6F && b3 == 0x74 && b4 == 0x3B
                then skipBytes 5 >> pure (RefCode 0x22)
                else named
        _ -> named
  where
    -- @lt;@ and @gt;@: second letter @t@, then @;@
    lit2 :: Int -> Int -> P Ref
    lit2 t code = do
        b1 <- peekByteAt 1
        b2 <- peekByteAt 2
        if b1 == t && b2 == 0x3B then skipBytes 3 >> pure (RefCode code) else named
    named :: P Ref
    named = do
        n <- name
        expect $(char ';') "';' after entity reference"
        pure (RefEntity n)
{-# INLINE reference #-}

-- | A character reference after @&#@: returns the (legal) code point.
charRef :: P Int
charRef = do
    x <- peekByte
    code <- if x == 0x78 then skipBytes 1 >> digits 16 0 False else digits 10 0 False
    expect $(char ';') "';' after character reference"
    unless (isXmlChar code) $
        failAt ("character reference to illegal character #" ++ show code)
    pure code
  where
    digits :: Int -> Int -> Bool -> P Int
    digits base !acc seen = do
        c <- peekByte
        let d
                | c >= 0x30 && c <= 0x39 = c - 0x30
                | base == 16 && c >= 0x61 && c <= 0x66 = c - 0x57
                | base == 16 && c >= 0x41 && c <= 0x46 = c - 0x37
                | otherwise = -1
        if d < 0
            then if seen then pure acc else failAt "expected digits in character reference"
            else skipBytes 1 >> digits base (min 0x110000 (acc * base + d)) True

-- | Number of bytes in the UTF-8 encoding of a code point.
utf8Length :: Int -> Int
utf8Length c
    | c < 0x80 = 1
    | c < 0x800 = 2
    | c < 0x10000 = 3
    | otherwise = 4
{-# INLINE utf8Length #-}

{- | One shared string per ASCII character, so that references like @&amp;@
allocate nothing.
-}
asciiStrings :: SmallArray B.ByteString
asciiStrings = smallArrayFromList [B.singleton (fromIntegral c) | c <- [0 .. 127 :: Int]]
{-# NOINLINE asciiStrings #-}

encodeChar :: Int -> B.ByteString
encodeChar c
    | c < 0x80 = indexSmallArray asciiStrings c
    | c < 0x800 = B.pack [w (0xC0 .|. shiftR c 6), w (0x80 .|. c .&. 0x3F)]
    | c < 0x10000 = B.pack [w (0xE0 .|. shiftR c 12), w (0x80 .|. shiftR c 6 .&. 0x3F), w (0x80 .|. c .&. 0x3F)]
    | otherwise =
        B.pack
            [ w (0xF0 .|. shiftR c 18)
            , w (0x80 .|. shiftR c 12 .&. 0x3F)
            , w (0x80 .|. shiftR c 6 .&. 0x3F)
            , w (0x80 .|. c .&. 0x3F)
            ]
  where
    w :: Int -> Word8
    w = fromIntegral

-- | The replacement text of a predefined entity, from its name.
predefined :: B.ByteString -> Maybe B.ByteString
predefined n = case B.length n of
    2
        | n == "lt" -> Just "<"
        | n == "gt" -> Just ">"
    3 | n == "amp" -> Just "&"
    4
        | n == "apos" -> Just "'"
        | n == "quot" -> Just "\""
    _ -> Nothing
{-# INLINE predefined #-}

--------------------------------------------------------------------------------
-- Attributes

-- | A quoted attribute value, normalised as for CDATA attributes.
attValue :: P B.ByteString
attValue = do
    q <- peekByte
    unless (q == 0x22 || q == 0x27) (failAt "expected a quoted attribute value")
    skipBytes 1
    let !quote = fromIntegral q
    chunk <- byteStringOf (scanAttr quote)
    c <- peekByte
    if c == q
        then skipBytes 1 >> pure chunk
        else attSlow q [chunk]
{-# INLINE attValue #-}

-- | Scan plain characters of an attribute value quoted with @quote@.
scanAttr :: Word8 -> P ()
scanAttr quote = do
    skipAttr quote
    c <- peekByte
    when (c == 0xEF) (checkEF >> scanAttr quote)

{- | Slow path of attribute value normalisation. @term@ is the closing quote,
or -1 when normalising entity replacement text (terminated by end of input).
In replacement text either quote is an ordinary character: the scanner
stops at @"@ there, and the loop takes it as text.
-}
attSlow :: Int -> [B.ByteString] -> P B.ByteString
attSlow term acc0 = go acc0
  where
    scanQuote = if term == 0x27 then 0x27 else 0x22
    go acc = do
        c <- peekByte
        if c == term
            then do
                when (term >= 0) (skipBytes 1)
                pure $! B.concat (reverse acc)
            else case c of
                0x26 ->
                    reference >>= \case
                        RefCode code -> go (encodeChar code : acc)
                        RefEntity n -> do
                            (t, simple) <- lookupGeneral n
                            if simple
                                then countExpansion (B.length t) >> go (B.map wsToSpace t : acc)
                                else do
                                    v <- withEntityText n t (attSlow (-1) [])
                                    go (v : acc)
                0x0D -> do
                    _ <- lineEnd -- CR, CRLF or (in replacement text) a kept CR: one space
                    go (" " : acc)
                0x0A -> skipBytes 1 >> go (" " : acc)
                0x09 -> skipBytes 1 >> go (" " : acc)
                0x3C -> failAt "'<' is not allowed in attribute values"
                _
                    | c == 0x22 || c == 0x27 -> do
                        -- the other quote character inside replacement text
                        skipBytes 1
                        more (B.singleton (fromIntegral c) : acc)
                    | c < 0x20 -> illegalChar c
                    | otherwise -> more acc
    more acc = do
        chunk <- byteStringOf (scanAttr scanQuote)
        go (if B.null chunk then acc else chunk : acc)
    wsToSpace w = if w == 0x09 || w == 0x0A || w == 0x0D then 0x20 else w

{- | Parse the attributes of a start tag, after the element name. Returns
them checked for uniqueness, with DTD defaults applied, and leaves the input
at the @>@ or @/>@ that ends the tag: follow with 'startTagEnd'.
-}
startTagAttrs :: B.ByteString -> P [Attribute]
startTagAttrs ename = do
    attrs <- go []
    env <- ask
    if M.null (envAttLists env)
        then pure attrs
        else case M.lookup ename (envAttLists env) of
            Nothing -> pure attrs
            Just al -> do
                let (attrs', k) = applyAttDefs al attrs
                countDefaults k
                pure attrs'
  where
    go acc =
        moreAttributes >>= \case
            False -> finish acc
            True -> do
                n <- name
                v <- attributeValueAfterName
                go (Attribute n v : acc)
    finish acc = case acc of
        [] -> pure []
        [a] -> pure [a]
        _ -> do
            let as = reverse acc
            case duplicate as of
                Just d -> failAt ("duplicate attribute '" ++ BC.unpack d ++ "'")
                Nothing -> pure as

{- | Like 'startTagAttrs', but without building a list: each attribute is
handed to @onAttr@ as soon as it is parsed, and @check@ runs once after
the last attribute (where 'startTagAttrs' checks uniqueness). DTD defaults
are not applied, so callers must use 'startTagAttrs' when the document
declares attribute lists. Leaves the input where 'startTagAttrs' does.
-}
startTagWith ::
    (B.ByteString -> B.ByteString -> FP.ParserT st Env PErr ()) ->
    FP.ParserT st Env PErr () ->
    FP.ParserT st Env PErr ()
startTagWith onAttr check = go
  where
    go =
        moreAttributes >>= \case
            False -> check
            True -> do
                n <- name
                v <- attributeValueAfterName
                onAttr n v
                go
{-# INLINE startTagWith #-}

{- | In a start tag, after the name or an attribute: 'True' if another
attribute follows (the whitespace before it consumed), 'False' at the
@>@ or @/>@ that ends the tag (not consumed).
-}
moreAttributes :: P Bool
moreAttributes = do
    c <- peekByte
    if
        | c == 0x3E || c == 0x2F -> pure False
        | isSpaceB c -> do
            skipSpaces
            c' <- peekByte
            pure (c' /= 0x3E && c' /= 0x2F)
        | c < 0 -> failAt "unexpected end of input in start tag"
        | otherwise -> failAt "expected whitespace, '>' or '/>' in start tag"
{-# INLINE moreAttributes #-}

-- | After an attribute name: @=@, with optional spaces around it, and the value.
attributeValueAfterName :: P B.ByteString
attributeValueAfterName = do
    skipSpaces
    expect $(char '=') "'=' after attribute name"
    skipSpaces
    attValue
{-# INLINE attributeValueAfterName #-}

{- | At a CR in character data, comments, CDATA sections, processing
instructions, entity values or attribute values: consume the line end
and return the character it stands for (attribute values then normalise
it to a space). Outside replacement text, CR and CRLF become LF (§2.11); in
replacement text (see 'envInEntity') a CR came from a character reference
and stays.
-}
lineEnd :: P Int
lineEnd = do
    skipBytes 1
    env <- ask
    if envInEntity env
        then pure 0x0D
        else do
            n <- peekByte
            if n == 0x0A then skipBytes 1 else pure ()
            pure 0x0A
{-# INLINE lineEnd #-}

{- | The end of a start tag, after its attributes: consumes @>@ and returns
'False', or consumes @/>@ and returns 'True' for an empty-element tag.
-}
startTagEnd :: P Bool
startTagEnd = do
    c <- peekByte
    if c == 0x3E
        then skipBytes 1 >> pure False
        else expect $(string "/>") "'>' or '/>'" >> pure True
{-# INLINE startTagEnd #-}

{- | Up to this many attributes, duplicates are found by comparing every
pair; above it, through a set ('firstRepeated'). Both find the same name,
so the limit only affects speed. The compact DOM has its own pairwise
check, on the stored names.
-}
smallAttrLimit :: Int
smallAttrLimit = 12

-- | The first attribute name that is repeated later.
duplicate :: [Attribute] -> Maybe B.ByteString
duplicate as
    | length as <= smallAttrLimit = quadratic as
    | otherwise = firstRepeated (map attrName as)
  where
    quadratic [] = Nothing
    quadratic (Attribute n _ : rest)
        | any ((== n) . attrName) rest = Just n
        | otherwise = quadratic rest

{- | The first name that is repeated later, through a set: scanning from the
right, the last name found among those after it is the first such name.
(The first name seen twice from the left can be a different one: in
@a b b a@ it is @b@, but @a@ is the one that is repeated later.)
-}
firstRepeated :: [B.ByteString] -> Maybe B.ByteString
firstRepeated = go S.empty Nothing . reverse
  where
    go _ found [] = found
    go seen found (n : rest)
        | S.member n seen = go seen (Just n) rest
        | otherwise = go (S.insert n seen) found rest

{- | Apply the declarations of an element type to the attributes of one of
its start tags: normalise the values of those not declared CDATA, and add
those with a default that are absent. Also returns the bytes added.
-}
applyAttDefs :: AttList -> [Attribute] -> ([Attribute], Int)
applyAttDefs al attrs
    | null attrs = (toList (alDefaults al), alDefaultBytes al)
    | otherwise =
        let attrs'
                | alNormalise al = map norm attrs
                | otherwise = attrs
            norm a@(Attribute n v) = case M.lookup n (alDefs al) of
                Just d | not (adCData d) -> Attribute n (collapseSpaces v)
                _ -> a
            present = S.fromList (map attrName attrs)
            added = [a | a <- toList (alDefaults al), not (S.member (attrName a) present)]
            !k = sum [B.length n + B.length v | Attribute n v <- added]
         in if Seq.null (alDefaults al) then (attrs', 0) else (attrs' ++ added, k)

collapseSpaces :: B.ByteString -> B.ByteString
collapseSpaces v
    | not (B.isPrefixOf " " v) && not (B.isSuffixOf " " v) && not (B.isInfixOf "  " v) = v
    | otherwise = B.intercalate " " (filter (not . B.null) (B.split 0x20 v))

-- | The rest of an end tag after its name: optional whitespace and @>@.
endTagTail :: P ()
endTagTail = do
    skipSpaces
    expect $(char '>') "'>' at end of end tag"
{-# INLINE endTagTail #-}

-- | After @</@: the end tag matching the given element name.
endTag :: B.ByteString -> P ()
endTag n = do
    Pos start <- getPos
    ok <- (byteString n >> pure True) <|> pure False
    c <- peekByte
    if ok && (c == 0x3E || isSpaceB c)
        then do
            skipSpaces
            expect $(char '>') "'>' at end of end tag"
        else do
            setPos (Pos start)
            actual <- name <|> pure ""
            -- the right name, followed by something else than '>'
            when (actual == n) endTagTail
            -- cut off by the end of the input: report it there, where more
            -- input would have made the difference
            Pos here <- getPos
            atEnd <- (< 0) <$> peekByte
            err
                ( PErr
                    (if atEnd && actual `B.isPrefixOf` n then here else start)
                    ( "mismatched end tag: expected </"
                        ++ BC.unpack n
                        ++ ">, found </"
                        ++ BC.unpack actual
                        ++ ">"
                    )
                )

--------------------------------------------------------------------------------
-- Literals

-- | A quoted literal (no references), validated by a predicate.
quoted :: (B.ByteString -> Bool) -> String -> P B.ByteString
quoted ok what = do
    v <- quotedRaw
    unless (ok v) (failAt ("invalid " ++ what ++ ": " ++ show v))
    pure v

-- | A quoted literal without any interpretation (system literals etc).
quotedRaw :: P B.ByteString
quotedRaw = do
    q <- peekByte
    unless (q == 0x22 || q == 0x27) (failAt "expected a quoted literal")
    skipBytes 1
    v <- byteStringOf (skipLit q)
    skipBytes 1
    pure v
  where
    skipLit q = do
        c <- peekByte
        if c == q
            then pure ()
            else
                if c < 0
                    then failAt "unterminated literal"
                    else
                        if c == 0xEF
                            then checkEF >> skipLit q
                            else
                                if c < 0x20 && not (isSpaceB c)
                                    then illegalChar c
                                    else skipBytes 1 >> skipLit q
