{-# LANGUAGE TemplateHaskell #-}

{- | The parsing machinery shared by the three front ends (the DOM in
"Text.XML.Fast.Parser", the compact DOM in "Text.XML.Fast.Compact" and the
fold in "Text.XML.Fast.SAX"): the parser monad, lexical productions,
references, attributes, document framing, the prolog and the DTD internal
subset. Each front end has its own content loop, built from these pieces.
-}
module Text.XML.Fast.Internal.Lexer (
    -- * Parser monad
    P,
    PErr (..),
    Env (..),
    Entity (..),
    AttDef (..),
    initialEnv,
    failAt,
    runTop,
    mkError,

    -- * Lexical
    name,
    scanCharData,
    charData,
    countExpansion,
    checkEF,
    skipSpaces,
    peekByte,
    peekByteAt,
    skipBytes,
    isSpaceB,
    contentLineEnd,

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
    endTag,
    endTagTail,
    Markup (..),
    markupKind,

    -- * Document framing
    rootOpener,
    documentEnd,

    -- * Prolog
    prolog,
    miscs,
    subsetEntityNames,
) where

import Control.Monad (unless, when)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (ord, toLower)
import Data.Map.Strict qualified as M
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, smallArrayFromList)
import Data.Set qualified as S
import Data.Word (Word8)
import FlatParse.Stateful hiding (Parser)
import FlatParse.Stateful qualified as FP

import Text.XML.Fast.Internal.Prim
import Text.XML.Fast.Internal.Tables
import Text.XML.Fast.Types

--------------------------------------------------------------------------------
-- Parser monad

-- | Errors carry the flatparse position (distance from the end of the buffer).
data PErr = PErr Int String

{- | The parser type, polymorphic in flatparse's state token so the same
lexer serves the pure front ends and the ST-based compact builder.
-}
type P a = forall st. FP.ParserT st Env PErr a

data Entity
    = {- | replacement text; 'True' if it contains no markup or references and
      can be inserted verbatim
      -}
      InternalEntity B.ByteString Bool
    | ExternalEntity
    | UnparsedEntity

data AttDef = AttDef
    { adName :: B.ByteString
    , adCData :: Bool
    , adDefault :: (Maybe B.ByteString)
    }

data Env = Env
    { envEntities :: (M.Map B.ByteString Entity)
    , envParams :: (M.Map B.ByteString Entity)
    , envAttLists :: (M.Map B.ByteString [AttDef])
    , envActive :: [B.ByteString]
    -- ^ entities currently being expanded (recursion detection)
    , envInEntity :: Bool
    {- ^ the input is entity replacement text, which was normalised when it
    was declared: a CR in it is a character reference's, and is kept. This
    is about the buffer being read, not the content loop: an element nested
    in replacement text is parsed by an ordinary element loop, still with
    this set (compare the @entityBody@ argument of the content loops)
    -}
    , envLaxUndeclared :: Bool
    {- ^ the DTD has declarations we did not read (an external subset or
    parameter entity references) and the document is not standalone: a
    reference to an undeclared entity is then not a well-formedness error
    (§4.1, WFC: Entity Declared) and is skipped
    -}
    , envOpts :: ParseOptions
    }

initialEnv :: ParseOptions -> Env
initialEnv o = Env M.empty M.empty M.empty [] False False o

failAt :: String -> P a
failAt msg = do
    Pos p <- getPos
    err (PErr p msg)
{-# NOINLINE failAt #-}

expect :: P () -> String -> P ()
expect p what = p <|> failAt ("expected " ++ what)
{-# INLINE expect #-}

-- | Run a parser over a whole buffer, converting errors to 'XmlError'.
runTop :: P a -> Env -> B.ByteString -> Either XmlError a
runTop p env bs = case runParser p env 0 bs of
    OK a _ _ -> Right a
    Fail -> Left (mkError bs 0 "malformed document")
    Err (PErr pos msg) -> Left (mkError bs (B.length bs - pos) msg)

mkError :: B.ByteString -> Int -> String -> XmlError
mkError bs off msg =
    let before = B.take off bs
        line = BC.count '\n' before + 1
        lastLine = snd (B.breakEnd (== 10) before)
        -- count characters, not bytes: skip UTF-8 continuation bytes
        col = B.length (B.filter (\w -> w .&. 0xC0 /= 0x80) lastLine) + 1
     in XmlError off line col msg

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
                skipBytes 1
                n <- peekByte
                when (n == 0x0A) (skipBytes 1)
                go ("\n" : chunk : acc)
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

{- | Look up a general entity, rejecting undeclared, external and unparsed
entities (which cannot be referenced from content in a non-validating,
non-fetching processor, or at all).

Returns @("", True)@ for a skipped undeclared entity (see 'envLaxUndeclared').
-}
lookupGeneral :: B.ByteString -> P (B.ByteString, Bool)
lookupGeneral n = do
    env <- ask
    case M.lookup n (envEntities env) of
        Just (InternalEntity t simple) -> pure (t, simple)
        Nothing | envLaxUndeclared env -> pure (B.empty, True)
        Just ExternalEntity -> failAt ("reference to external entity '" ++ BC.unpack n ++ "' (external entities are not loaded)")
        Just UnparsedEntity -> failAt ("reference to unparsed entity '" ++ BC.unpack n ++ "'")
        Nothing -> failAt ("undeclared entity '" ++ BC.unpack n ++ "'")

{- | Run a parser over an entity's replacement text, with recursion, depth and
expansion-size checks. The parser must consume the whole text.
-}
withEntityText :: B.ByteString -> B.ByteString -> P a -> P a
withEntityText ename txt p = do
    (env', n') <- enterEntity ename txt
    entityResult ename (runParser (p <* entityEnd) env' n' txt)

{- | The checks and environment for expanding an entity: returns the
environment and expansion counter to parse its replacement text with.
Shared by the pure and the 'ST'-based front ends.
-}
enterEntity :: B.ByteString -> B.ByteString -> P (Env, Int)
enterEntity ename txt = do
    env <- ask
    let opts = envOpts env
        active = envActive env
    when (ename `elem` active) $
        failAt ("recursive reference to entity '" ++ BC.unpack ename ++ "'")
    when (length active >= optEntityDepthLimit opts) $
        failAt "entity references nested too deeply"
    n <- get
    let n' = n + B.length txt
    when (n' > optEntityExpansionLimit opts) $
        failAt "entity expansion limit exceeded"
    pure (env{envActive = ename : active, envInEntity = True}, n')

-- | Replacement text must be consumed completely.
entityEnd :: FP.ParserT st Env PErr ()
entityEnd = eof <|> failAt "unexpected content"

-- | Propagate the result of parsing replacement text.
entityResult :: B.ByteString -> Result PErr a -> P a
entityResult ename = \case
    OK a n'' _ -> put n'' >> pure a
    Fail -> failAt ("malformed replacement text in entity '" ++ BC.unpack ename ++ "'")
    Err (PErr _ msg) -> failAt ("in entity '" ++ BC.unpack ename ++ "': " ++ msg)

-- | Count verbatim-inserted replacement text against the expansion limit.
countExpansion :: Int -> P ()
countExpansion k = do
    n <- get
    env <- ask
    let n' = n + k
    when (n' > optEntityExpansionLimit (envOpts env)) $ failAt "entity expansion limit exceeded"
    put n'
{-# INLINE countExpansion #-}

--------------------------------------------------------------------------------
-- Attributes

-- | A quoted attribute value, normalised as for CDATA attributes.
attValue :: P B.ByteString
attValue = do
    q <- peekByte
    mask <- case q of
        0x22 -> pure cAttrDQ
        0x27 -> pure cAttrSQ
        _ -> failAt "expected a quoted attribute value"
    skipBytes 1
    chunk <- byteStringOf (scanAttr mask)
    c <- peekByte
    if c == q
        then skipBytes 1 >> pure chunk
        else attSlow q mask [chunk]
{-# INLINE attValue #-}

scanAttr :: Word8 -> P ()
scanAttr mask = do
    skipAttr (if mask == cAttrDQ then 0x22 else 0x27)
    c <- peekByte
    when (c == 0xEF) (checkEF >> scanAttr mask)

{- | Slow path of attribute value normalisation. @term@ is the closing quote,
or -1 when normalising entity replacement text (terminated by end of input).
-}
attSlow :: Int -> Word8 -> [B.ByteString] -> P B.ByteString
attSlow term mask acc0 = go acc0
  where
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
                                    v <- withEntityText n t (attSlow (-1) cAttrDQ [])
                                    go (v : acc)
                0x0D -> do
                    skipBytes 1
                    inEnt <- envInEntity <$> ask
                    unless inEnt do
                        n <- peekByte
                        when (n == 0x0A) (skipBytes 1)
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
        chunk <- byteStringOf (scanAttr mask)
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
    pure $! if M.null (envAttLists env) then attrs else applyAttDefs env ename attrs
  where
    go acc = do
        c <- peekByte
        if c == 0x3E || c == 0x2F
            then finish acc
            else
                if isSpaceB c
                    then do
                        skipSpaces
                        c' <- peekByte
                        if c' == 0x3E || c' == 0x2F
                            then finish acc
                            else do
                                n <- name
                                v <- attributeValueAfterName
                                go (Attribute n v : acc)
                    else
                        if c < 0
                            then failAt "unexpected end of input in start tag"
                            else failAt "expected whitespace, '>' or '/>' in start tag"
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
    go = do
        c <- peekByte
        if c == 0x3E || c == 0x2F
            then check
            else
                if isSpaceB c
                    then do
                        skipSpaces
                        c' <- peekByte
                        if c' == 0x3E || c' == 0x2F
                            then check
                            else do
                                n <- name
                                v <- attributeValueAfterName
                                onAttr n v
                                go
                    else
                        if c < 0
                            then failAt "unexpected end of input in start tag"
                            else failAt "expected whitespace, '>' or '/>' in start tag"
{-# INLINE startTagWith #-}

-- | After an attribute name: @=@, with optional spaces around it, and the value.
attributeValueAfterName :: P B.ByteString
attributeValueAfterName = do
    skipSpaces
    expect $(char '=') "'=' after attribute name"
    skipSpaces
    attValue
{-# INLINE attributeValueAfterName #-}

{- | At a CR in content: consume the line end and return the character it
stands for. Outside replacement text, CR and CRLF become LF (§2.11); in
replacement text (see 'envInEntity') a CR came from a character reference
and stays.
-}
contentLineEnd :: P Int
contentLineEnd = do
    skipBytes 1
    env <- ask
    if envInEntity env
        then pure 0x0D
        else do
            n <- peekByte
            if n == 0x0A then skipBytes 1 else pure ()
            pure 0x0A
{-# INLINE contentLineEnd #-}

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
pair; above it, through a set. The compact DOM has its own copy of the
check and uses the same limit, so that both report the same name when
several are repeated.
-}
smallAttrLimit :: Int
smallAttrLimit = 12

-- | The first attribute name that is repeated later.
duplicate :: [Attribute] -> Maybe B.ByteString
duplicate as
    | length as <= smallAttrLimit = quadratic as
    | otherwise = viaSet S.empty as
  where
    quadratic [] = Nothing
    quadratic (Attribute n _ : rest)
        | any ((== n) . attrName) rest = Just n
        | otherwise = quadratic rest
    viaSet _ [] = Nothing
    viaSet s (Attribute n _ : rest)
        | S.member n s = Just n
        | otherwise = viaSet (S.insert n s) rest

applyAttDefs :: Env -> B.ByteString -> [Attribute] -> [Attribute]
applyAttDefs env ename attrs = case M.lookup ename (envAttLists env) of
    Nothing -> attrs
    Just defs ->
        let norm (Attribute n v) = case lookupDef n defs of
                Just d | not (adCData d) -> Attribute n (collapseSpaces v)
                _ -> Attribute n v
            present = map attrName attrs
            defaults = [Attribute (adName d) v | d <- defs, Just v <- [adDefault d], adName d `notElem` present]
         in map norm attrs ++ defaults
  where
    lookupDef n = foldr (\d r -> if adName d == n then Just d else r) Nothing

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
            err
                ( PErr
                    start
                    ( "mismatched end tag: expected </"
                        ++ BC.unpack n
                        ++ ">, found </"
                        ++ BC.unpack actual
                        ++ ">"
                    )
                )

--------------------------------------------------------------------------------
-- Document framing

-- | Before the root element: consume its @<@, or fail.
rootOpener :: P ()
rootOpener = do
    c <- peekByte
    if c /= 0x3C
        then failAt "expected the root element"
        else
            markupKind >>= \case
                MStartTag -> pure ()
                _ -> failAt "expected the root element"

-- | After the root element: the comments and PIs that may follow, then the end.
documentEnd :: P [Misc]
documentEnd = do
    epi <- miscs
    eof <|> failAt "unexpected content after the root element"
    pure epi

--------------------------------------------------------------------------------
-- Prolog

-- | Comments, PIs and whitespace outside the root element.
miscs :: P [Misc]
miscs = go []
  where
    go acc = do
        skipSpaces
        ($(string "<!--") >> comment >>= \c -> go (MiscComment c : acc))
            <|> ($(string "<?") >> instruction >>= \i -> go (MiscInstruction i : acc))
            <|> pure (reverse acc)

{- | The whole prolog. Returns it together with the environment established
by the internal subset.
-}
prolog :: P (Prolog, Env)
prolog = do
    decl <- (do $(string "<?xml"); space1; Just <$> xmlDecl) <|> pure Nothing
    before <- miscs
    env <- ask
    let standalone = (decl >>= declStandalone) == Just True
    mdt <- ($(string "<!DOCTYPE") >> Just <$> doctypeDecl standalone env) <|> pure Nothing
    case mdt of
        Nothing -> pure (Prolog decl before Nothing [], env)
        Just (dt, env') -> do
            after <- local (const env') miscs
            pure (Prolog decl before (Just dt) after, env')

-- | After @<?xml@ and whitespace.
xmlDecl :: P XmlDecl
xmlDecl = do
    expect $(string "version") "'version' in XML declaration"
    ver <- eq >> quoted (\v -> "1." `B.isPrefixOf` v && B.length v > 2 && BC.all (\c -> c >= '0' && c <= '9') (B.drop 2 v)) "version number"
    enc <- (do space1; $(string "encoding"); Just <$> (eq >> quoted validEnc "encoding name")) <|> pure Nothing
    sa <- (do space1; $(string "standalone"); eq; Just <$> quoted (\v -> v == "yes" || v == "no") "'yes' or 'no'") <|> pure Nothing
    skipSpaces
    expect $(string "?>") "'?>' at end of XML declaration"
    pure (XmlDecl ver enc (fmap (== "yes") sa))
  where
    eq = skipSpaces >> expect $(char '=') "'='" >> skipSpaces
    validEnc v = case BC.uncons v of
        Just (c, rest) -> isAlpha c && BC.all (\x -> isAlpha x || (x >= '0' && x <= '9') || x == '.' || x == '_' || x == '-') rest
        Nothing -> False
    isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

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

--------------------------------------------------------------------------------
-- Document type declaration

-- | After @<!DOCTYPE@.
doctypeDecl :: Bool -> Env -> P (Doctype, Env)
doctypeDecl standalone env0 = do
    requireSpace
    n <- name
    ext <-
        ( do
            space1
            lookahead ($(string "SYSTEM") <|> $(string "PUBLIC"))
            Just <$> externalID False
        )
            <|> pure Nothing
    skipSpaces
    c <- peekByte
    (subset, env1) <-
        if c == 0x5B
            then do
                skipBytes 1
                (raw, st) <- withByteString (intSubset (DtdState env0 True False [])) (\st raw -> pure (raw, st))
                expect $(char ']') "']' at end of internal subset"
                skipSpaces
                pure (Just raw, (dtdEnv st){envLaxUndeclared = dtdSawPERef st})
            else pure (Nothing, env0)
    expect $(char '>') "'>' at end of document type declaration"
    let lax = not standalone && (envLaxUndeclared env1 || ext /= Nothing)
        env2 =
            if optProcessDoctype (envOpts env0)
                then env1{envLaxUndeclared = lax}
                else env0
    pure (Doctype n ext subset, env2)

-- | Accumulated state while processing the internal subset.
data DtdState = DtdState
    { dtdEnv :: Env
    , dtdProcess :: Bool
    {- ^ becomes False after a reference to a parameter entity that was not
    read; later entity and attribute-list declarations are then ignored
    (XML 1.0 §5.1)
    -}
    , dtdSawPERef :: Bool
    , dtdNotations :: [B.ByteString]
    }

-- | Markup declarations until @]@ (not consumed) or end of input.
intSubset :: DtdState -> P DtdState
intSubset st = do
    skipSpaces
    c <- peekByte
    case c of
        0x5D -> pure st
        -1 -> pure st
        0x25 -> do
            skipBytes 1
            n <- name
            expect $(char ';') "';' after parameter entity reference"
            st <- pure st{dtdSawPERef = True}
            case M.lookup n (envParams (dtdEnv st)) of
                Just (InternalEntity t _) | dtdProcess st -> do
                    st' <-
                        local (const (dtdEnv st)) $
                            withEntityText n t (intSubset st)
                    intSubset st'
                Just _ -> intSubset st{dtdProcess = False}
                Nothing -> intSubset st{dtdProcess = False}
        _ -> do
            st' <- local (const (dtdEnv st)) (markupDecl st)
            intSubset st'

markupDecl :: DtdState -> P DtdState
markupDecl st =
    $( switch
        [|
            case _ of
                "<!--" -> comment >> pure st
                "<?" -> instruction >> pure st
                "<!ENTITY" -> entityDecl st
                "<!ATTLIST" -> attlistDecl st
                "<!ELEMENT" -> elementDecl >> pure st
                "<!NOTATION" -> notationDecl >>= \n -> pure st{dtdNotations = n : dtdNotations st}
                _ -> failAt "expected a markup declaration in the internal subset"
            |]
     )

endDecl :: P ()
endDecl = skipSpaces >> expect $(char '>') "'>' at end of declaration"

{- | @SYSTEM "..."@ or @PUBLIC "..." "..."@. With @allowPublicOnly@ (notations)
the system literal after a public identifier is optional.
-}
externalID :: Bool -> P ExternalID
externalID allowPublicOnly =
    ($(string "SYSTEM") >> requireSpace >> SystemID <$> quotedRaw)
        <|> ( $(string "PUBLIC") >> requireSpace >> do
                pub <- quoted (BC.all isPubid) "public identifier"
                if allowPublicOnly
                    then
                        ( do
                            space1
                            q <- peekByte
                            if q == 0x22 || q == 0x27 then PublicID pub <$> quotedRaw else pure (PublicID pub "")
                        )
                            <|> pure (PublicID pub "")
                    else requireSpace >> PublicID pub <$> quotedRaw
            )
        <|> failAt "expected 'SYSTEM' or 'PUBLIC'"
  where
    isPubid c =
        c == ' '
            || c == '\r'
            || c == '\n'
            || (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9')
            || c `elem` ("-'()+,./:=?;!*#@$_%" :: String)

-- | After @<!ENTITY@.
entityDecl :: DtdState -> P DtdState
entityDecl st = do
    requireSpace
    isPE <- ($(char '%') >> requireSpace >> pure True) <|> pure False
    n <- name
    requireSpace
    q <- peekByte
    ent <-
        if q == 0x22 || q == 0x27
            then do
                v <- entityValue
                pure (InternalEntity v (B.notElem 0x3C v && B.notElem 0x26 v))
            else do
                _ <- externalID False
                ndata <-
                    if isPE
                        then pure False
                        else
                            (do space1; $(string "NDATA"); requireSpace; _ <- name; pure True) <|> pure False
                pure (if ndata then UnparsedEntity else ExternalEntity)
    endDecl
    if not (dtdProcess st)
        then pure st
        else do
            let env = dtdEnv st
                -- the first declaration of an entity is binding
                ins = M.insertWith (\_ old -> old) n ent
            pure
                st
                    { dtdEnv =
                        if isPE
                            then env{envParams = ins (envParams env)}
                            else env{envEntities = ins (envEntities env)}
                    }

{- | A quoted entity value: character references are expanded, general entity
references are kept (checked for syntax), parameter entity references are
rejected (not allowed inside declarations in the internal subset).
-}
entityValue :: P B.ByteString
entityValue = do
    q <- peekByte
    skipBytes 1
    go q []
  where
    go q acc = do
        chunk <- byteStringOf (scan q)
        let !acc' = if B.null chunk then acc else chunk : acc
        c <- peekByte
        case c of
            _ | c == q -> skipBytes 1 >> pure (B.concat (reverse acc'))
            0x26 -> do
                n <- peekByteAt 1
                if n == 0x23
                    then do
                        skipBytes 2
                        code <- charRef
                        go q (encodeChar code : acc')
                    else do
                        -- general entity references, the predefined ones included,
                        -- are bypassed: kept verbatim for expansion at use
                        raw <- byteStringOf do
                            skipBytes 1
                            _ <- name
                            expect $(char ';') "';' after entity reference"
                        go q (raw : acc')
            0x25 -> failAt "parameter entity references are not allowed within markup declarations in the internal subset"
            0x0D -> do
                skipBytes 1
                n <- peekByte
                when (n == 0x0A) (skipBytes 1)
                go q ("\n" : acc')
            -1 -> failAt "unterminated entity value"
            _ -> illegalChar c
    scan q = do
        c <- peekByte
        if c == q || c == 0x26 || c == 0x25 || c == 0x0D || c < 0
            then pure ()
            else
                if c == 0xEF
                    then checkEF >> scan q
                    else
                        if c < 0x20 && c /= 0x09 && c /= 0x0A
                            then pure ()
                            else skipBytes 1 >> scan q

-- | After @<!ATTLIST@.
attlistDecl :: DtdState -> P DtdState
attlistDecl st = do
    requireSpace
    ename <- name
    defs <- go []
    if not (dtdProcess st)
        then pure st
        else do
            let env = dtdEnv st
                existing = M.findWithDefault [] ename (envAttLists env)
                -- the first declaration of an attribute is binding
                new = [d | d <- defs, adName d `notElem` map adName existing]
                merged = existing ++ dedupe new
            pure st{dtdEnv = env{envAttLists = M.insert ename merged (envAttLists env)}}
  where
    dedupe [] = []
    dedupe (d : ds) = d : dedupe (filter ((/= adName d) . adName) ds)
    go acc = do
        skipSpaces
        c <- peekByte
        if c == 0x3E
            then skipBytes 1 >> pure (reverse acc)
            else do
                n <- name
                requireSpace
                cdata <- attType
                requireSpace
                dflt <- defaultDecl
                let dflt' = if cdata then dflt else collapseSpaces <$> dflt
                go (AttDef n cdata dflt' : acc)
    attType =
        $( switch
            [|
                case _ of
                    "CDATA" -> pure True
                    "IDREFS" -> pure False
                    "IDREF" -> pure False
                    "ID" -> pure False
                    "ENTITY" -> pure False
                    "ENTITIES" -> pure False
                    "NMTOKENS" -> pure False
                    "NMTOKEN" -> pure False
                    "NOTATION" -> requireSpace >> enumeration name >> pure False
                    "(" -> skipBytes (-1) >> enumeration nmtoken >> pure False
                    _ -> failAt "expected an attribute type"
                |]
         )
    enumeration item = do
        expect $(char '(') "'('"
        skipSpaces
        _ <- item
        let more = do
                skipSpaces
                ($(char '|') >> skipSpaces >> item >> more)
                    <|> expect $(char ')') "')' or '|' in enumeration"
        more
    defaultDecl =
        ($(string "#REQUIRED") >> pure Nothing)
            <|> ($(string "#IMPLIED") >> pure Nothing)
            <|> ($(string "#FIXED") >> requireSpace >> Just <$> attValue)
            <|> (Just <$> attValue)

-- | After @<!ELEMENT@.
elementDecl :: P ()
elementDecl = do
    requireSpace
    _ <- name
    requireSpace
    ($(string "EMPTY") <|> $(string "ANY") <|> contentModel)
    endDecl
  where
    contentModel = do
        expect $(char '(') "'(', 'EMPTY' or 'ANY' in element declaration"
        skipSpaces
        ($(string "#PCDATA") >> mixed) <|> (children >> occurrence)
    mixed = do
        skipSpaces
        ($(char ')') >> (($(char '*')) <|> pure ()))
            <|> ( do
                    let names = do
                            skipSpaces
                            ($(char '|') >> skipSpaces >> name >> names)
                                <|> expect $(string ")*") "')*' after mixed content names"
                    names
                )
    -- after '(' and spaces: the rest of a choice or sequence
    children = do
        cp
        skipSpaces
        c <- peekByte
        case c of
            0x29 -> skipBytes 1
            0x7C -> sepBy 0x7C
            0x2C -> sepBy 0x2C
            _ -> failAt "expected ')', '|' or ',' in content model"
    sepBy sep = do
        skipBytes 1
        skipSpaces
        cp
        skipSpaces
        c <- peekByte
        if c == sep
            then sepBy sep
            else
                if c == 0x29
                    then skipBytes 1
                    else failAt "inconsistent or missing separator in content model"
    cp = do
        c <- peekByte
        if c == 0x28
            then skipBytes 1 >> skipSpaces >> children
            else () <$ name
        occurrence
    occurrence = $(char '?') <|> $(char '*') <|> $(char '+') <|> pure ()

-- | After @<!NOTATION@.
notationDecl :: P B.ByteString
notationDecl = do
    requireSpace
    n <- name
    requireSpace
    _ <- externalID True
    endDecl
    pure n

{- | Names of all general and parameter entities and notations declared in an
internal subset (as kept in 'doctypeInternalSubset').
-}
subsetEntityNames :: B.ByteString -> [B.ByteString]
subsetEntityNames raw =
    case runParser (intSubset (DtdState (initialEnv defaultParseOptions) True False [])) (initialEnv defaultParseOptions) 0 raw of
        OK st _ _ -> M.keys (envEntities (dtdEnv st)) ++ M.keys (envParams (dtdEnv st)) ++ dtdNotations st
        _ -> []
