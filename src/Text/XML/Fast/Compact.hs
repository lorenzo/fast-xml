{- | A compact, array-backed DOM.

The whole element tree is stored in a single unboxed array of 'Int's that
holds offsets into the input (and into a side buffer for the few strings
that had to be decoded). Building it allocates almost nothing on the
Haskell heap, so the garbage collector has nothing to traverse or copy:
this is the fastest way to get a navigable tree out of a large document.

Nodes are lightweight cursors ('Node'); strings are produced on access as
zero-copy slices. The parser performs exactly the same well-formedness
checks and entity processing as "Text.XML.Fast.Parser", and 'toElement'
converts to the ordinary DOM. 'textT' and 'textContentT' return 'T.Text'
without validating the UTF-8 again.

@
import qualified Text.XML.Fast.Compact as C

titles :: ByteString -> Either XmlError [ByteString]
titles input = do
  doc <- C.parse input
  pure (map C.textContent (C.descendantsNamed \"title\" (C.root doc)))
@

A 'Document' keeps the whole input buffer alive, and so do the strings
returned by 'name', 'text', 'attr' and the rest, which are mostly slices of
it. To keep part of a large document without the rest, copy the strings
you keep, or convert a subtree with 'toElement' and copy it with
'Text.XML.Fast.Types.copyElement'. See "Text.XML.Fast#memory".

Text containing references or carriage returns is checked while parsing
but decoded only when it is read: 'text' and 'textContent' decode such
nodes each time they are called (other text is returned as a slice).
Entity references whose replacement text contains markup are expanded
while parsing, as they produce nodes.
-}
module Text.XML.Fast.Compact (
    -- * Parsing
    Document,
    parse,
    parseWith,
    root,
    prolog,
    epilog,

    -- * Nodes
    Node,
    NodeKind (..),
    kind,
    isElement,
    name,
    text,
    textT,
    attributes,
    attr,

    -- * Navigation
    children,
    childElements,
    childrenNamed,
    child,
    descendants,
    descendantsNamed,
    textContent,
    textContentT,

    -- * Conversion
    toElement,
    toNode,
    toDocument,
) where

import Control.Monad (unless, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Map.Strict qualified as M
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Set qualified as Set
import Data.Word (Word8)
import FlatParse.Stateful (
    ParserST,
    Pos (..),
    Result (..),
    ask,
    eof,
    getPos,
    liftST,
    local,
    runParserST,
    setPos,
    (<|>),
 )
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, minusPtr, nullPtr, plusPtr)
import Foreign.Storable (pokeByteOff)
import GHC.Exts (Int (I#), int2Addr#)

import Data.Text qualified as T
import Text.XML.Fast.Internal.Encoding (toUtf8)
import Text.XML.Fast.Internal.Lexer hiding (name, prolog)
import Text.XML.Fast.Internal.Lexer qualified as L
import Text.XML.Fast.Internal.Prim (matchEndName)
import Text.XML.Fast.Internal.Text (utf8Text)
import Text.XML.Fast.Types hiding (Document (..), Node (..))
import Text.XML.Fast.Types qualified as T

--------------------------------------------------------------------------------
-- Representation
--
-- The node array holds one record per node, in document order:
--
--   element      0, nameOff, nameLen, attrCount, end,
--                (attrNameOff, attrNameLen, valueOff, valueLen) * attrCount
--                ...children follow, up to index `end`
--   text         1, off, len
--   raw text     5, off, len   (an input slice with references or CRs,
--                               decoded on access, see 'decodeRaw')
--   CDATA        2, off, len
--   comment      3, off, len
--   PI           4, targetOff, targetLen, dataOff, dataLen
--
-- An offset >= 0 points into the input; an offset o < 0 points to position
-- (-o - 1) of the side buffer.

tElement, tText, tCData, tComment, tPI, tRaw :: Int
tElement = 0
tText = 1
tCData = 2
tComment = 3
tPI = 4
tRaw = 5

-- | A parsed document.
data Document = Document
    { cdInput :: B.ByteString
    , cdSide :: B.ByteString
    , cdNodes :: PrimArray Int
    , cdProlog :: Prolog
    , cdEpilog :: [Misc]
    , cdEntities :: M.Map B.ByteString B.ByteString
    {- ^ replacement text of the plain-text general entities, for decoding
    raw text records
    -}
    }

-- | A cursor pointing at a node of a 'Document'.
data Node = Node Document Int

data NodeKind = ElementNode | TextNode | CDataNode | CommentNode | InstructionNode
    deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Parsing

parse :: B.ByteString -> Either XmlError Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> B.ByteString -> Either XmlError Document
parseWith opts input = case toUtf8 input of
    Left (off, msg) -> Left (XmlError off 1 (off + 1) msg)
    Right bs -> runST do
        b <- newBuilder bs
        r <- runParserST (document b) (initialEnv opts) 0 bs
        case r of
            OK (pro, epi, env) _ _ -> Right <$> finish b pro epi env
            Err (PErr pos msg) -> pure (Left (mkError bs (B.length bs - pos) msg))
            Fail -> pure (Left (mkError bs 0 "malformed document"))

type PS s = ParserST s Env PErr

document :: Builder s -> PS s (Prolog, [Misc], Env)
document b = do
    (pro, env) <- prolog'
    local (const env) do
        c <- peekByte
        if c /= 0x3C
            then (failAt "expected the root element")
            else do
                markupKind >>= \case
                    MStartTag -> pure ()
                    _ -> (failAt "expected the root element")
                element b
                epi <- miscs
                eof <|> (failAt "unexpected content after the root element")
                pure (pro, epi, env)
  where
    prolog' = L.prolog

-- | The root element, after @<@.
element :: Builder s -> PS s ()
element b = do
    i <- startElement b (-1)
    empty <- wasEmptyTag
    unless empty do
        content b False i
        endName b i
    liftST (closeElement b i)

{- | Parse a start tag after @<@ and write its record; returns its index.
Attributes go straight into the array as they are parsed. Until the
element is closed, its @end@ slot holds the index of its parent.
-}
startElement :: Builder s -> Int -> PS s Int
startElement b parent = do
    n <- L.name
    env <- ask
    if M.null (envAttLists env)
        then do
            i <- liftST (openElement b n [] parent)
            startTagWith (\an av -> liftST (addAttr b i an av)) (checkAttrs b i)
            pure i
        else do
            -- DTD attribute defaults and normalisation: the list-based path
            as <- startTagRest n
            liftST (openElement b n as parent)
{-# INLINE startElement #-}

{- | After @</@: the end tag of the open element @i@. A name stored as a
slice of the input is compared in place; anything else (a mismatch, or a
name from decoded entity text) goes through 'endTag', which also produces
the error message.
-}
endName :: Builder s -> Int -> PS s ()
endName b i = do
    off <- liftST (readMutVar (bNodes b) >>= \arr -> readPrimArray arr (i + 1))
    len <- liftST (readMutVar (bNodes b) >>= \arr -> readPrimArray arr (i + 2))
    -- a non-negative offset lies within the input: 'strRef' only stores one
    -- after checking that (a check here would cost an allocation per end tag)
    if off < 0
        then slow off len
        else do
            let !(I# a) = bBase b + off
                !(I# l) = len
            ok <- matchEndName (int2Addr# a) l
            if ok then endTagTail else slow off len
  where
    slow off len = do
        n <- liftST (stored b off len)
        endTag n
{-# INLINE endName #-}

{- | Same structure as the content loop of "Text.XML.Fast.Parser", writing
records instead of building nodes. Character data is appended to the
current text record as it is found (see 'textBS'), so text is merged across
references and entity expansions without intermediate lists.

Nested elements do not recurse: the loop carries the index of the
innermost open element and returns at the end tag of @base@.
-}
content :: Builder s -> Bool -> Int -> PS s ()
content b inEnt base = go base
  where
    go !cur = do
        t <- charData
        c0 <- peekByte
        if not inEnt && (c0 == 0x26 || c0 == 0x0D)
            then do
                -- a reference or CR: unless text is already open (after an entity
                -- expansion), keep the run as raw text
                open <- liftST (readPrimArray (bState b) 1)
                if open < 0
                    then rawRun b (inputOffset b t) (not (B.null t))
                    else liftST (textBS b t)
                c <- peekByte
                dispatch cur c
            else do
                liftST (textBS b t)
                dispatch cur c0

    dispatch !cur c =
        case c of
            0x3C ->
                markupKind >>= \case
                    MStartTag -> do
                        i <- startElement b cur
                        empty <- wasEmptyTag
                        if empty then liftST (closeElement b i) >> go cur else go i
                    MEndTag
                        | cur /= base -> do
                            endName b cur
                            parent <- liftST do
                                arr <- readMutVar (bNodes b)
                                readPrimArray arr (cur + 4)
                            liftST (closeElement b cur)
                            go parent
                        | inEnt -> failAt "end tag without matching start tag in entity replacement text"
                        | otherwise -> pure ()
                    MComment -> do
                        x <- comment
                        liftST (emitString b tComment x)
                        go cur
                    MCData -> do
                        x <- cdataSection
                        liftST (emitString b tCData x)
                        go cur
                    MPI -> do
                        i <- instruction
                        liftST (emitPI b i)
                        go cur
            0x26 ->
                reference >>= \case
                    RefCode code -> liftST (textCode b code) >> go cur
                    RefEntity n -> do
                        (txt, simple) <- lookupGeneral n
                        if simple
                            then countExpansion (B.length txt) >> liftST (textBS b txt) >> go cur
                            else do
                                env <- ask
                                liftST (materialize b (envEntities env))
                                (env', cnt) <- enterEntity n txt
                                r <- liftST (runParserST (content b True cur <* entityEnd) env' cnt txt)
                                entityResult n r
                                go cur
            0x0D -> do
                skipBytes 1
                inEntity <- envInEntity <$> ask
                if inEntity
                    then liftST (textCode b 0x0D) >> go cur
                    else do
                        n <- peekByte
                        if n == 0x0A then skipBytes 1 else pure ()
                        liftST (textCode b 0x0A)
                        go cur
            -1
                | inEnt && cur == base -> pure ()
                | otherwise -> failAt "unexpected end of input: unclosed element"
            _ -> failAt "illegal character in content"

{- | Continue a run of character data at top level that has reached a
reference or a CR: scan on through references and line ends without
decoding them, and store the run as a raw text record (a slice of the
input, decoded on access). References are still checked (declared, valid
characters, expansion limit). Stops before an entity reference whose
replacement text contains markup, which the caller expands.

@start@ is the input offset where the run began; @out@ whether the text
so far decodes to at least one character (a run of references to empty
entities makes no node). Kept out of line: the common case, text without
references, never gets here.
-}
rawRun :: Builder s -> Int -> Bool -> PS s ()
rawRun b start = go
  where
    go !out = do
        c <- peekByte
        Pos here <- getPos
        case c of
            0x26 ->
                reference >>= \case
                    RefCode _ -> more True
                    RefEntity n -> do
                        (txt, simple) <- lookupGeneral n
                        if simple
                            then countExpansion (B.length txt) >> more (out || not (B.null txt))
                            else setPos (Pos here) >> finish' here out
            0x0D -> do
                skipBytes 1
                n <- peekByte
                if n == 0x0A then skipBytes 1 else pure ()
                more True
            _ -> finish' here out
    more !out = do
        t <- charData
        go (out || not (B.null t))
    finish' here out =
        liftST (emitRun b start (B.length (bInput b) - here - start) (if out then 1 else 2))
{-# NOINLINE rawRun #-}

--------------------------------------------------------------------------------
-- Builder

data Builder s = Builder
    { bNodes :: MutVar s (MutablePrimArray s Int)
    , bSide :: MutVar s (MutableByteArray s)
    , bState :: MutablePrimArray s Int
    {- ^ 0: node words used, 1: index of a text record that may be extended
    (or -1), 2: side buffer bytes used
    -}
    , bInput :: B.ByteString
    , bBase :: Int
    {- ^ address of the input buffer. Only used to read memory while
    parsing, when it is alive: flatparse's 'runParserST' holds the input
    (through 'Data.ByteString.Unsafe.unsafeUseAsCString') for the whole
    parse, including the parsing of entity replacement text. Outside of
    that it is only used for arithmetic, to tell slices of the input apart.
    -}
    }

newBuilder :: B.ByteString -> ST s (Builder s)
newBuilder bs = do
    -- about one word per four input bytes fits typical markup without a resize
    nodes <- newPrimArray (max 64 (B.length bs `div` 4))
    side <- newByteArray 256
    st <- newPrimArray 3
    writePrimArray st 0 0
    writePrimArray st 1 (-1)
    writePrimArray st 2 0
    nv <- newMutVar nodes
    sv <- newMutVar side
    let BI.BS fp _ = bs
    pure (Builder nv sv st bs (unsafeForeignPtrToPtr fp `minusPtr` nullPtr))

-- | Reserve @k@ words; returns the array and the index of the first one.
reserve :: Builder s -> Int -> ST s (MutablePrimArray s Int, Int)
reserve b k = do
    arr <- readMutVar (bNodes b)
    used <- readPrimArray (bState b) 0
    cap <- getSizeofMutablePrimArray arr
    arr' <-
        if used + k <= cap
            then pure arr
            else do
                a <- resizeMutablePrimArray arr (max (used + k) (2 * cap))
                writeMutVar (bNodes b) a
                pure a
    writePrimArray (bState b) 0 (used + k)
    pure (arr', used)
{-# INLINE reserve #-}

{- | The offset of a string: its position in the input if it is a slice of
it, otherwise a copy in the side buffer.
-}
strRef :: Builder s -> B.ByteString -> ST s Int
strRef b (BI.BS fp len)
    | len == 0 = pure 0
    | p >= bBase b && p + len <= bBase b + B.length (bInput b) = pure (p - bBase b)
    | otherwise = do
        side <- readMutVar (bSide b)
        used <- readPrimArray (bState b) 2
        cap <- getSizeofMutableByteArray side
        side' <-
            if used + len <= cap
                then pure side
                else do
                    s' <- resizeMutableByteArray side (max (used + len) (2 * cap))
                    writeMutVar (bSide b) s'
                    pure s'
        unsafeIOToST $ withForeignPtr fp \ptr -> unsafeSTToIO (copyPtrToMutableByteArray side' used ptr len)
        writePrimArray (bState b) 2 (used + len)
        pure (negate used - 1)
  where
    p = unsafeForeignPtrToPtr fp `minusPtr` nullPtr

-- | Make sure the side buffer can hold @need@ bytes.
ensureSide :: Builder s -> Int -> ST s (MutableByteArray s)
ensureSide b need = do
    side <- readMutVar (bSide b)
    cap <- getSizeofMutableByteArray side
    if need <= cap
        then pure side
        else do
            s' <- resizeMutableByteArray side (max need (2 * cap))
            writeMutVar (bSide b) s'
            pure s'
{-# INLINE ensureSide #-}

-- | Copy bytes from a 'B.ByteString' into the side buffer.
copyIn :: MutableByteArray s -> Int -> B.ByteString -> ST s ()
copyIn side pos (BI.BS fp len) =
    unsafeIOToST $ withForeignPtr fp \ptr -> unsafeSTToIO (copyPtrToMutableByteArray side pos ptr len)

{- | Reserve @k@ bytes at the end of the current text run: opens a text
record if there is none, and moves the current one to the end of the side
buffer if it is not there yet (this happens once per text node). Returns
the side buffer position to write the @k@ bytes at.
-}
sideRun :: Builder s -> Int -> ST s Int
sideRun b k = do
    prev <- readPrimArray (bState b) 1
    used <- readPrimArray (bState b) 2
    if prev < 0
        then do
            _ <- ensureSide b (used + k)
            (arr, i) <- reserve b 3
            writePrimArray arr i tText
            writePrimArray arr (i + 1) (negate used - 1)
            writePrimArray arr (i + 2) k
            writePrimArray (bState b) 1 i
            writePrimArray (bState b) 2 (used + k)
            pure used
        else do
            arr <- readMutVar (bNodes b)
            off <- readPrimArray arr (prev + 1)
            len <- readPrimArray arr (prev + 2)
            if off < 0 && negate off - 1 + len == used
                then do
                    _ <- ensureSide b (used + k)
                    writePrimArray arr (prev + 2) (len + k)
                    writePrimArray (bState b) 2 (used + k)
                    pure used
                else do
                    side <- ensureSide b (used + len + k)
                    if off >= 0
                        then copyIn side used (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
                        else copyMutableByteArray side used side (negate off - 1) len
                    writePrimArray arr (prev + 1) (negate used - 1)
                    writePrimArray arr (prev + 2) (len + k)
                    writePrimArray (bState b) 2 (used + len + k)
                    pure (used + len)

{- | Append character data: a slice of the input stays a zero-copy reference
as long as it is the whole text node.
-}
textBS :: Builder s -> B.ByteString -> ST s ()
textBS b t@(BI.BS fp len)
    | len == 0 = pure ()
    | otherwise = do
        prev <- readPrimArray (bState b) 1
        let p = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr) - bBase b
            inInput = p >= 0 && p + len <= B.length (bInput b)
        if prev < 0 && inInput
            then do
                (arr, i) <- reserve b 3
                writePrimArray arr i tText
                writePrimArray arr (i + 1) p
                writePrimArray arr (i + 2) len
                writePrimArray (bState b) 1 i
            else do
                pos <- sideRun b len
                side <- readMutVar (bSide b)
                copyIn side pos t
{-# INLINE textBS #-}

-- | Append one character, UTF-8 encoded.
textCode :: Builder s -> Int -> ST s ()
textCode b c = do
    let n = utf8Length c
    pos <- sideRun b n
    side <- readMutVar (bSide b)
    let w i x = writeByteArray side (pos + i) (fromIntegral x :: Word8)
    case n of
        1 -> w 0 c
        2 -> w 0 (0xC0 .|. shiftR c 6) >> w 1 (0x80 .|. c .&. 0x3F)
        3 -> w 0 (0xE0 .|. shiftR c 12) >> w 1 (0x80 .|. shiftR c 6 .&. 0x3F) >> w 2 (0x80 .|. c .&. 0x3F)
        _ ->
            w 0 (0xF0 .|. shiftR c 18)
                >> w 1 (0x80 .|. shiftR c 12 .&. 0x3F)
                >> w 2 (0x80 .|. shiftR c 6 .&. 0x3F)
                >> w 3 (0x80 .|. c .&. 0x3F)

-- | The input offset of a slice of the input.
inputOffset :: Builder s -> B.ByteString -> Int
inputOffset b (BI.BS fp _) = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr) - bBase b
{-# INLINE inputOffset #-}

{- | Record a run of character data found by 'rawRun' and leave it open
(@k@: 0 plain text, 1 raw text, 2 nothing).
-}
emitRun :: Builder s -> Int -> Int -> Int -> ST s ()
emitRun b off len k
    | len == 0 || k == 2 = pure ()
    | otherwise = do
        (arr, i) <- reserve b 3
        writePrimArray arr i (if k == 1 then tRaw else tText)
        writePrimArray arr (i + 1) off
        writePrimArray arr (i + 2) len
        writePrimArray (bState b) 1 i
{-# INLINE emitRun #-}

{- | If the open text record is raw, decode it into the side buffer so that
more text can be appended to it.
-}
materialize :: Builder s -> M.Map B.ByteString Entity -> ST s ()
materialize b ents = do
    prev <- readPrimArray (bState b) 1
    unless (prev < 0) do
        arr <- readMutVar (bNodes b)
        tag <- readPrimArray arr prev
        when (tag == tRaw) do
            off <- readPrimArray arr (prev + 1)
            len <- readPrimArray arr (prev + 2)
            let simple = M.mapMaybe (\case InternalEntity t True -> Just t; _ -> Nothing) ents
                t = decodeRaw simple (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
            o <- strRef b t
            arr' <- readMutVar (bNodes b)
            writePrimArray arr' prev tText
            writePrimArray arr' (prev + 1) o
            writePrimArray arr' (prev + 2) (B.length t)

noText :: Builder s -> ST s ()
noText b = writePrimArray (bState b) 1 (-1)
{-# INLINE noText #-}

emitString :: Builder s -> Int -> B.ByteString -> ST s ()
emitString b tag s = do
    off <- strRef b s
    (arr, i) <- reserve b 3
    writePrimArray arr i tag
    writePrimArray arr (i + 1) off
    writePrimArray arr (i + 2) (B.length s)
    noText b

emitPI :: Builder s -> Instruction -> ST s ()
emitPI b (Instruction t d) = do
    o1 <- strRef b t
    o2 <- strRef b d
    (arr, i) <- reserve b 5
    writePrimArray arr i tPI
    writePrimArray arr (i + 1) o1
    writePrimArray arr (i + 2) (B.length t)
    writePrimArray arr (i + 3) o2
    writePrimArray arr (i + 4) (B.length d)
    noText b

openElement :: Builder s -> B.ByteString -> [Attribute] -> Int -> ST s Int
openElement b n as parent = do
    no <- strRef b n
    let k = length as
    (arr0, i) <- reserve b (5 + 4 * k)
    writePrimArray arr0 i tElement
    writePrimArray arr0 (i + 1) no
    writePrimArray arr0 (i + 2) (B.length n)
    writePrimArray arr0 (i + 3) k
    writePrimArray arr0 (i + 4) parent
    let go _ [] = pure ()
        go j (Attribute an av : rest) = do
            ao <- strRef b an
            vo <- strRef b av
            arr <- readMutVar (bNodes b)
            writePrimArray arr j ao
            writePrimArray arr (j + 1) (B.length an)
            writePrimArray arr (j + 2) vo
            writePrimArray arr (j + 3) (B.length av)
            go (j + 4) rest
    go (i + 5) as
    noText b
    pure i
{-# INLINE openElement #-}

-- | Append an attribute to element @i@, which must be the last record.
addAttr :: Builder s -> Int -> B.ByteString -> B.ByteString -> ST s ()
addAttr b i an av = do
    ao <- strRef b an
    vo <- strRef b av
    (arr, j) <- reserve b 4
    writePrimArray arr j ao
    writePrimArray arr (j + 1) (B.length an)
    writePrimArray arr (j + 2) vo
    writePrimArray arr (j + 3) (B.length av)
    k <- readPrimArray arr (i + 3)
    writePrimArray arr (i + 3) (k + 1)
{-# INLINE addAttr #-}

{- | Reject duplicate attribute names of element @i@, reporting the same
name as 'startTagRest' would.
-}
checkAttrs :: Builder s -> Int -> PS s ()
checkAttrs b i = do
    r <- liftST do
        arr <- readMutVar (bNodes b)
        k <- readPrimArray arr (i + 3)
        if k < 2
            then pure Nothing
            else
                if k <= 12
                    then do
                        -- the first attribute that has a later duplicate
                        let outer a
                                | a >= k - 1 = pure Nothing
                                | otherwise = do
                                    !o1 <- readPrimArray arr (i + 5 + 4 * a)
                                    !l1 <- readPrimArray arr (i + 6 + 4 * a)
                                    let inner c
                                            | c >= k = outer (a + 1)
                                            | otherwise = do
                                                !o2 <- readPrimArray arr (i + 5 + 4 * c)
                                                !l2 <- readPrimArray arr (i + 6 + 4 * c)
                                                same <- if l1 /= l2 then pure False else sameBytes b o1 o2 l1
                                                if same then Just <$> stored b o1 l1 else inner (c + 1)
                                    inner (a + 1)
                        outer 0
                    else do
                        ns <-
                            mapM
                                ( \a -> do
                                    o <- readPrimArray arr (i + 5 + 4 * a)
                                    l <- readPrimArray arr (i + 6 + 4 * a)
                                    stored b o l
                                )
                                [0 .. k - 1]
                        pure (firstRepeat ns)
    case r of
        Nothing -> pure ()
        Just d -> failAt ("duplicate attribute '" ++ map (toEnum . fromIntegral) (B.unpack d) ++ "'")
  where
    firstRepeat = goS Set.empty
    goS _ [] = Nothing
    goS s (n : rest)
        | Set.member n s = Just n
        | otherwise = goS (Set.insert n s) rest

-- | Byte @j@ of a stored string.
byteAt :: Builder s -> Int -> Int -> ST s Word8
byteAt b off j
    | off >= 0 = pure (BU.unsafeIndex (bInput b) (off + j))
    | otherwise = do
        side <- readMutVar (bSide b)
        readByteArray side (negate off - 1 + j)
{-# INLINE byteAt #-}

-- | Whether two stored strings of length @len@ are equal.
sameBytes :: Builder s -> Int -> Int -> Int -> ST s Bool
sameBytes b o1 o2 len = go 0
  where
    go j
        | j >= len = pure True
        | otherwise = do
            x <- byteAt b o1 j
            y <- byteAt b o2 j
            if x == y then go (j + 1) else pure False

{- | A stored string as a 'B.ByteString' (a copy if it is in the side
buffer, which can still move).
-}
stored :: Builder s -> Int -> Int -> ST s B.ByteString
stored b off len
    | off >= 0 = pure (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
    | otherwise = do
        side <- readMutVar (bSide b)
        unsafeIOToST $ BI.create len \ptr ->
            unsafeSTToIO (copyMutableByteArrayToPtr ptr side (negate off - 1) len)

closeElement :: Builder s -> Int -> ST s ()
closeElement b i = do
    used <- readPrimArray (bState b) 0
    arr <- readMutVar (bNodes b)
    writePrimArray arr (i + 4) used
    noText b
{-# INLINE closeElement #-}

finish :: Builder s -> Prolog -> [Misc] -> Env -> ST s Document
finish b pro epi env = do
    arr <- readMutVar (bNodes b)
    used <- readPrimArray (bState b) 0
    shrinkMutablePrimArray arr used
    nodes <- unsafeFreezePrimArray arr
    sideLen <- readPrimArray (bState b) 2
    side <-
        if sideLen == 0
            then pure B.empty
            else do
                mba <- readMutVar (bSide b)
                unsafeIOToST $ BI.create sideLen \ptr -> unsafeSTToIO (copyMutableByteArrayToPtr ptr mba 0 sideLen)
    let ents = M.mapMaybe (\case InternalEntity t True -> Just t; _ -> Nothing) (envEntities env)
    pure (Document (bInput b) side nodes pro epi ents)

--------------------------------------------------------------------------------
-- Access

root :: Document -> Node
root d = Node d 0

prolog :: Document -> Prolog
prolog = cdProlog

-- | Comments and processing instructions after the root element.
epilog :: Document -> [Misc]
epilog = cdEpilog

at :: Document -> Int -> Int
at d = indexPrimArray (cdNodes d)
{-# INLINE at #-}

str :: Document -> Int -> Int -> B.ByteString
str d off len
    | off >= 0 = BU.unsafeTake len (BU.unsafeDrop off (cdInput d))
    | otherwise = BU.unsafeTake len (BU.unsafeDrop (negate off - 1) (cdSide d))
{-# INLINE str #-}

kind :: Node -> NodeKind
kind (Node d i) = case at d i of
    0 -> ElementNode
    2 -> CDataNode
    3 -> CommentNode
    4 -> InstructionNode
    _ -> TextNode

isElement :: Node -> Bool
isElement (Node d i) = at d i == tElement
{-# INLINE isElement #-}

{- | The name of an element, or the target of a processing instruction;
empty for other nodes. A slice of the input: see "Text.XML.Fast#memory".
-}
name :: Node -> B.ByteString
name (Node d i)
    | t == tElement || t == tPI = str d (at d (i + 1)) (at d (i + 2))
    | otherwise = B.empty
  where
    t = at d i

{- | The content of a text, CDATA or comment node, or the data of a
processing instruction; empty for elements (see 'textContent'). Text with
references is decoded into a new string on each call; anything else is a
slice of the input (or, next to entities containing markup, of the buffer
of values decoded while parsing). See "Text.XML.Fast#memory".
-}
text :: Node -> B.ByteString
text (Node d i)
    | t == tElement = B.empty
    | t == tPI = str d (at d (i + 3)) (at d (i + 4))
    | otherwise = textAt d i
  where
    t = at d i

{- | 'text' as 'T.Text'. The input was validated as UTF-8 when it was
parsed, so this does not validate again. It shares memory exactly as
'text' does (see "Text.XML.Fast#memory"), except when the input buffer
was not allocated by GHC (memory-mapped, say), when it is a copy. Use
'T.copy' to keep a small string without the document.
-}
textT :: Node -> T.Text
textT = utf8Text . text

-- | The string of a text, raw text, CDATA or comment record.
textAt :: Document -> Int -> B.ByteString
textAt d j
    | at d j == tRaw = decodeRaw (cdEntities d) s
    | otherwise = s
  where
    s = str d (at d (j + 1)) (at d (j + 2))

{- | Decode a raw text record: references and line ends, as the parser would
have. The slice was checked when it was parsed, so this does not
validate.

Predefined and character references never decode to more bytes than
they take up, so the common case writes into one buffer of the slice's
size in a single pass, copying the text between references in bulk. A
reference to a declared text entity can expand, and switches to
'decodeRawPieces'.
-}
decodeRaw :: M.Map B.ByteString B.ByteString -> B.ByteString -> B.ByteString
decodeRaw ents src = case BI.unsafeCreateUptoN' (B.length src) fill of
    (out, True) -> out
    (_, False) -> decodeRawPieces ents src
  where
    fill dst = do
        n <- decodeInto src dst
        pure (max n 0, n >= 0)
{-# NOINLINE decodeRaw #-}

{- | Decode a raw slice into a buffer of at least its length; returns the
number of bytes written, or -1 if it refers to a declared text entity
(which can expand: use 'decodeRawPieces'). Never reads outside the slice
or writes more than its length, whatever the slice holds.
-}
decodeInto :: B.ByteString -> Ptr Word8 -> IO Int
decodeInto src dst = BU.unsafeUseAsCString src \csrc -> loop (castPtr csrc) 0 0
  where
    len = B.length src
    at' i = BU.unsafeIndex src i
    -- the next '&' or CR at or after i (or len)
    special !i !lim
        | i >= len = len
        | i >= lim = case B.findIndex (\w -> w == 0x26 || w == 0x0D) (BU.unsafeDrop i src) of
            Just k -> i + k
            Nothing -> len
        | otherwise = let w = at' i in if w == 0x26 || w == 0x0D then i else special (i + 1) lim
    -- the ';' ending the reference at i, or len if there is none (which the
    -- parser rules out, but the scan does not rely on it)
    semi !i
        | i >= len = len
        | at' i == 0x3B = i
        | otherwise = semi (i + 1)
    loop :: Ptr Word8 -> Int -> Int -> IO Int
    loop sp !i !o = do
        let !j = special i (i + 32)
            !plain = j - i
        when (plain > 0) (copyBytes (dst `plusPtr` o) (sp `plusPtr` i) plain)
        let !o1 = o + plain
        if j >= len
            then pure o1
            else
                if at' j == 0x0D
                    then do
                        pokeByteOff dst o1 (0x0A :: Word8)
                        loop sp (if j + 1 < len && at' (j + 1) == 0x0A then j + 2 else j + 1) (o1 + 1)
                    else do
                        let !k = semi (j + 1)
                        if k >= len
                            then pure (-1) -- not a reference: leave it to the checked path
                            else
                                if at' (j + 1) == 0x23
                                    then do
                                        !n <- writeUtf8 dst o1 (codeAt (j + 2) k)
                                        loop sp (k + 1) (o1 + n)
                                    else case predefinedAt (j + 1) (k - j - 1) of
                                        0 -> pure (-1)
                                        w -> pokeByteOff dst o1 w >> loop sp (k + 1) (o1 + 1)
    -- the code point of the digits in [i, k)
    codeAt i k
        | at' i == 0x78 = go16 (i + 1) 0
        | otherwise = go10 i 0
      where
        go10 !j !acc = if j >= k then acc else go10 (j + 1) (acc * 10 + fromIntegral (at' j) - 48)
        go16 !j !acc = if j >= k then acc else go16 (j + 1) (acc * 16 + hexVal (at' j))
    hexVal w
        | w <= 0x39 = fromIntegral w - 48
        | w >= 0x61 = fromIntegral w - 87
        | otherwise = fromIntegral w - 55
    -- the byte a predefined entity name at i of length n stands for, or 0
    predefinedAt i n = case at' i of
        0x61
            | n == 3 && at' (i + 1) == 0x6D && at' (i + 2) == 0x70 -> 0x26
            | n == 4 && at' (i + 1) == 0x70 && at' (i + 2) == 0x6F && at' (i + 3) == 0x73 -> 0x27
        0x6C | n == 2 && at' (i + 1) == 0x74 -> 0x3C
        0x67 | n == 2 && at' (i + 1) == 0x74 -> 0x3E
        0x71 | n == 4 && at' (i + 1) == 0x75 && at' (i + 2) == 0x6F && at' (i + 3) == 0x74 -> 0x22
        _ -> 0 :: Word8

-- | The byte a predefined entity name stands for, or 0.
predefinedByte :: Word8 -> Int -> B.ByteString -> Word8
predefinedByte c n ref = case c of
    0x61
        | n == 3 && ref == "amp" -> 0x26
        | n == 4 && ref == "apos" -> 0x27
    0x6C | n == 2 && ref == "lt" -> 0x3C
    0x67 | n == 2 && ref == "gt" -> 0x3E
    0x71 | n == 4 && ref == "quot" -> 0x22
    _ -> 0

-- | The value of the digits of a character reference (after @&#@).
charCode :: B.ByteString -> Int
charCode num = case B.uncons num of
    Just (0x78, h) -> B.foldl' (\a w -> a * 16 + hexVal w) 0 h
    _ -> B.foldl' (\a w -> a * 10 + fromIntegral w - 48) 0 num
  where
    hexVal w
        | w <= 0x39 = fromIntegral w - 48
        | w >= 0x61 = fromIntegral w - 87
        | otherwise = fromIntegral w - 55

-- | Write a code point as UTF-8; returns the number of bytes.
writeUtf8 :: Ptr Word8 -> Int -> Int -> IO Int
writeUtf8 p o c
    | c < 0x80 = w 0 c >> pure 1
    | c < 0x800 = w 0 (0xC0 .|. shiftR c 6) >> w 1 (0x80 .|. c .&. 0x3F) >> pure 2
    | c < 0x10000 =
        w 0 (0xE0 .|. shiftR c 12)
            >> w 1 (0x80 .|. shiftR c 6 .&. 0x3F)
            >> w 2 (0x80 .|. c .&. 0x3F)
            >> pure 3
    | otherwise =
        w 0 (0xF0 .|. shiftR c 18)
            >> w 1 (0x80 .|. shiftR c 12 .&. 0x3F)
            >> w 2 (0x80 .|. shiftR c 6 .&. 0x3F)
            >> w 3 (0x80 .|. c .&. 0x3F)
            >> pure 4
  where
    w i x = pokeByteOff p (o + i) (fromIntegral x :: Word8)

{- | 'decodeRaw' for text that refers to declared entities. Named references
other than the predefined ones are looked up in the plain-text entities;
a missing one (an undeclared entity that the parser was allowed to skip)
decodes to nothing.
-}
decodeRawPieces :: M.Map B.ByteString B.ByteString -> B.ByteString -> B.ByteString
decodeRawPieces ents = B.concat . go
  where
    go s = case B.findIndex (\w -> w == 0x26 || w == 0x0D) s of
        Nothing -> [s | not (B.null s)]
        Just i ->
            let pre = BU.unsafeTake i s
                rest = BU.unsafeDrop (i + 1) s
                more
                    | BU.unsafeIndex s i == 0x0D =
                        "\n" : go (if not (B.null rest) && BU.unsafeHead rest == 0x0A then BU.unsafeTail rest else rest)
                    | otherwise =
                        let (ref, r) = B.break (== 0x3B) rest
                         in refText ref : go (B.drop 1 r)
             in if B.null pre then more else pre : more
    refText ref = case B.uncons ref of
        Just (0x23, num) -> encodeChar (charCode num)
        Just (c, _) | w <- predefinedByte c (B.length ref) ref, w /= 0 -> B.singleton w
        _ -> M.findWithDefault B.empty ref ents

{- | The attributes of an element, in document order. Names and values are
slices of the input, or of a buffer of values decoded while parsing: see
"Text.XML.Fast#memory".
-}
attributes :: Node -> [Attribute]
attributes (Node d i)
    | at d i /= tElement = []
    | otherwise =
        [ Attribute (str d (at d j) (at d (j + 1))) (str d (at d (j + 2)) (at d (j + 3)))
        | k <- [0 .. at d (i + 3) - 1]
        , let j = i + 5 + 4 * k
        ]

-- | The value of an attribute of an element, shared like 'attributes'.
attr :: B.ByteString -> Node -> Maybe B.ByteString
attr n (Node d i)
    | at d i /= tElement = Nothing
    | otherwise = go 0
  where
    count = at d (i + 3)
    go k
        | k >= count = Nothing
        | otherwise =
            let j = i + 5 + 4 * k
             in if at d (j + 1) == B.length n && str d (at d j) (at d (j + 1)) == n
                    then Just (str d (at d (j + 2)) (at d (j + 3)))
                    else go (k + 1)

-- | Index of the record after this node's subtree.
next :: Document -> Int -> Int
next d i = case at d i of
    0 -> at d (i + 4)
    4 -> i + 5
    _ -> i + 3
{-# INLINE next #-}

-- | All child nodes.
children :: Node -> [Node]
children (Node d i)
    | at d i /= tElement = []
    | otherwise = go (i + 5 + 4 * at d (i + 3))
  where
    end = at d (i + 4)
    go j
        | j >= end = []
        | otherwise = Node d j : go (next d j)

childElements :: Node -> [Node]
childElements = filter isElement . children
{-# INLINE childElements #-}

childrenNamed :: B.ByteString -> Node -> [Node]
childrenNamed n = filter (\c -> isElement c && name c == n) . children

child :: B.ByteString -> Node -> Maybe Node
child n e = case childrenNamed n e of
    (c : _) -> Just c
    [] -> Nothing

{- | All descendant elements in document order (excluding the node itself).
A linear scan of the node array.
-}
descendants :: Node -> [Node]
descendants (Node d i)
    | at d i /= tElement = []
    | otherwise = go (i + 5 + 4 * at d (i + 3))
  where
    end = at d (i + 4)
    go j
        | j >= end = []
        | at d j == tElement = Node d j : go (j + 5 + 4 * at d (j + 3))
        | otherwise = go (next d j)

descendantsNamed :: B.ByteString -> Node -> [Node]
descendantsNamed n = filter ((== n) . name) . descendants

{- | Concatenated text and CDATA of all descendants. Decodes raw text
straight into the result. For an element, always a new string of its own,
built on each call.
-}
textContent :: Node -> B.ByteString
textContent nd@(Node d i)
    | at d i /= tElement = text nd
    | otherwise = case BI.unsafeCreateUptoN' bound fill of
        (out, True) -> out
        (_, False) -> B.concat (pieces first)
  where
    first = i + 5 + 4 * at d (i + 3)
    end = at d (i + 4)
    isText t = t == tText || t == tCData || t == tRaw
    -- decoding never makes a raw record longer, except through declared
    -- entities (then 'fill' gives up and the pieces are concatenated)
    bound = go first 0
      where
        go !j !acc
            | j >= end = acc
            | isText t = go (j + 3) (acc + at d (j + 2))
            | t == tElement = go (j + 5 + 4 * at d (j + 3)) acc
            | otherwise = go (next d j) acc
          where
            t = at d j
    fill :: Ptr Word8 -> IO (Int, Bool)
    fill dst = go first 0
      where
        go !j !o
            | j >= end = pure (o, True)
            | t == tRaw = do
                n <- decodeInto (str d (at d (j + 1)) (at d (j + 2))) (dst `plusPtr` o)
                if n < 0 then pure (o, False) else go (j + 3) (o + n)
            | isText t = do
                let s' = str d (at d (j + 1)) (at d (j + 2))
                BU.unsafeUseAsCStringLen s' \(p, l) -> copyBytes (dst `plusPtr` o) (castPtr p) l
                go (j + 3) (o + B.length s')
            | t == tElement = go (j + 5 + 4 * at d (j + 3)) o
            | otherwise = go (next d j) o
          where
            t = at d j
    pieces j
        | j >= end = []
        | isText t = let !x = textAt d j in x : pieces (j + 3)
        | t == tElement = pieces (j + 5 + 4 * at d (j + 3))
        | otherwise = pieces (next d j)
      where
        t = at d j

{- | 'textContent' as 'T.Text', without validating it again (see 'textT').
For an element, a new string of its own.
-}
textContentT :: Node -> T.Text
textContentT = utf8Text . textContent

-- | Convert to the ordinary DOM. Only valid for element nodes.
toElement :: Node -> Element
toElement nd = Element (name nd) (attributes nd) (map toNode (children nd))

toNode :: Node -> T.Node
toNode nd = case kind nd of
    ElementNode -> T.NodeElement (toElement nd)
    TextNode -> T.NodeText (text nd)
    CDataNode -> T.NodeCData (text nd)
    CommentNode -> T.NodeComment (text nd)
    InstructionNode -> T.NodeInstruction (Instruction (name nd) (text nd))

toDocument :: Document -> T.Document
toDocument d = T.Document (cdProlog d) (toElement (root d)) (cdEpilog d)
