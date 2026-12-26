{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

{- | A compact, array-backed DOM.

The whole element tree is stored in a single unboxed array of 'Int's that
holds offsets into the input (and into a side buffer for the few strings
that had to be decoded). Building it allocates almost nothing on the
Haskell heap, so the garbage collector has nothing to traverse or copy:
this is the fastest way to get a navigable tree out of a large document.

Nodes are lightweight cursors ('Node'); strings are produced on access,
as zero-copy slices where possible (text with references is decoded on
access, see below). The parser performs exactly the same well-formedness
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

    -- * Pattern matching
    -- $patterns
    pattern Element,
    pattern Elem,
    pattern Text,
    pattern CData,
    pattern Comment,
    pattern Instruction,

    -- * Conversion
    toElement,
    toNode,
    toDocument,
) where

import Control.Monad (foldM, unless, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Coerce (coerce)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Word (Word8)
import FlatParse.Stateful (
    ParserST,
    Pos (..),
    Result (..),
    ask,
    getPos,
    liftST,
    local,
    runParserST,
    setPos,
 )
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, minusPtr, nullPtr, plusPtr)
import GHC.Exts (Int (I#), int2Addr#)

import Data.Text qualified as T
import Text.XML.Fast.Internal.Encoding (prepare)
import Text.XML.Fast.Internal.Lexer hiding (name)
import Text.XML.Fast.Internal.Lexer qualified as L
import Text.XML.Fast.Internal.EntityText (EntityText (..))
import Text.XML.Fast.Internal.Prim (matchEndName)
import Text.XML.Fast.Internal.Prolog (documentEnd, rootOpener)
import Text.XML.Fast.Internal.Prolog qualified as Prolog
import Text.XML.Fast.Internal.RawText (decodeInto, decodeRaw)
import Text.XML.Fast.Internal.Text (utf8Text)
import Text.XML.Fast.Types hiding (Document (..), Element (..), Instruction (..), Node (..))
import Text.XML.Fast.Types qualified as DOM

--------------------------------------------------------------------------------
-- Representation
--
-- The node array holds one record per node, in document order. Indices into
-- it count words ('Int's); string offsets and lengths count bytes.
--
-- Element record at index i:
--
--   i + 0   TagElement
--   i + 1   name offset
--   i + 2   name length
--   i + 3   attribute count k
--   i + 4   while the element is open: the index of its parent (-1 for the
--           root). Once closed: the index just past its subtree.
--   i + 5   attributes, four words each: name offset, name length, value
--           offset, value length ('attrIndex')
--
-- Its children follow, from 'firstChild' (i + 5 + 4 * k) up to the end of
-- its subtree ('subtreeEnd'). Open elements thus form a linked stack through
-- slot 4, which is how the builder parses arbitrarily deep documents
-- without recursing: closing an element reads its parent from slot 4, then
-- overwrites it with the end index.
--
-- Other records:
--
--   TagText          off, len    text, as it reads
--   TagDeferredText  off, len    an input slice with references or CRs,
--                                decoded on access ("...Internal.RawText")
--   TagCData         off, len
--   TagComment       off, len
--   TagPI            targetOff, targetLen, dataOff, dataLen
--
-- A string offset ('StrRef') >= 0 is a position in the input. One < 0 is a
-- position in the side buffer, which holds strings that are not slices of
-- the input (decoded text, names from entity replacement text): position 0
-- is stored as -1, position 1 as -2, and so on. In the parent slot and in
-- the builder's open-text slot, -1 is instead a "none" marker.

pattern TagElement, TagText, TagCData, TagComment, TagPI, TagDeferredText :: Int
pattern TagElement = 0
pattern TagText = 1
pattern TagCData = 2
pattern TagComment = 3
pattern TagPI = 4
pattern TagDeferredText = 5

{- | Where a string is, as stored in a record slot: an offset into the
input, or a position in the side buffer (stored negated, see above). A
newtype, so that it cannot be mixed up with the positions and lengths
around it: an offset or position is only ever turned into one, or read
back, through the functions below.
-}
newtype StrRef = StrRef Int

-- | A string at offset @off@ of the input.
inputRef :: Int -> StrRef
inputRef = StrRef
{-# INLINE inputRef #-}

-- | A string at position @pos@ of the side buffer.
sideRef :: Int -> StrRef
sideRef pos = StrRef (negate pos - 1)
{-# INLINE sideRef #-}

-- | Whether the string is in the side buffer (else in the input).
inSide :: StrRef -> Bool
inSide (StrRef off) = off < 0
{-# INLINE inSide #-}

-- | The input offset of a string in the input.
inputOffsetOf :: StrRef -> Int
inputOffsetOf (StrRef off) = off
{-# INLINE inputOffsetOf #-}

-- | The side buffer position of a string in the side buffer.
sidePosition :: StrRef -> Int
sidePosition (StrRef off) = negate off - 1
{-# INLINE sidePosition #-}

readRef :: MutablePrimArray s Int -> Int -> ST s StrRef
readRef arr i = StrRef <$> readPrimArray arr i
{-# INLINE readRef #-}

writeRef :: MutablePrimArray s Int -> Int -> StrRef -> ST s ()
writeRef arr i (StrRef off) = writePrimArray arr i off
{-# INLINE writeRef #-}

-- | The index of attribute @k@ of the element record at @i@.
attrIndex :: Int -> Int -> Int
attrIndex i k = i + 5 + 4 * k
{-# INLINE attrIndex #-}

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
parseWith opts input = case prepare opts input of
    Left err -> Left err
    Right (env0, bs, fix) -> runST do
        b <- newBuilder bs
        r <- runParserST (document b) env0 0 bs
        case r of
            OK (pro, epi, env) _ _ -> Right <$> finish b pro epi env
            Err (PErr pos msg) -> pure (Left (fix (mkError bs (B.length bs - pos) msg)))
            Fail -> pure (Left (fix (mkError bs 0 "malformed document")))

-- | The shared lexer, run in the builder's 'ST' thread.
type STParser s = ParserST s Env PErr

document :: Builder s -> STParser s (Prolog, [Misc], Env)
document b = do
    (pro, env0) <- Prolog.prolog
    env <- liftST (prepareDecls b env0)
    local (const env) do
        rootOpener
        element b
        epi <- documentEnd
        pure (pro, epi, env)

-- | The root element, after @<@.
element :: Builder s -> STParser s ()
element b = do
    i <- startElement b (-1)
    empty <- startTagEnd
    unless empty do
        content b False i
        endName b i
    liftST (closeElement b i)

{- | Parse a start tag after @<@, up to its @>@ or @/>@, and write its
record; returns its index. Attributes go straight into the array as they
are parsed. Until the element is closed, slot 4 holds @parent@.
-}
startElement :: Builder s -> Int -> STParser s Int
startElement b parent = do
    n <- L.name
    env <- ask
    if M.null (envAttLists env)
        then do
            i <- liftST (openElement b M.empty n [] parent)
            startTagWith (\an av -> liftST (addAttr b i an av)) (checkAttrs b i)
            pure i
        else do
            -- DTD attribute defaults and normalisation: the list-based path
            as <- startTagAttrs n
            liftST (openElement b (envStored env) n as parent)
{-# INLINE startElement #-}

{- | After @</@: the end tag of the open element @i@. A name stored as a
slice of the input is compared in place; anything else (a mismatch, or a
name from decoded entity text) goes through 'endTag', which also produces
the error message.
-}
endName :: Builder s -> Int -> STParser s ()
endName b i = do
    (ref, len) <- liftST do
        arr <- readMutVar (bNodes b)
        (,) <$> readRef arr (i + 1) <*> readPrimArray arr (i + 2)
    -- a string in the input lies within it: 'strRef' only stores one after
    -- checking that (a check here would cost an allocation per end tag)
    if inSide ref
        then slow ref len
        else do
            let !(I# a) = bBase b + inputOffsetOf ref
                !(I# l) = len
            ok <- matchEndName (int2Addr# a) l
            if ok then endTagTail else slow ref len
  where
    slow ref len = do
        n <- liftST (stored b ref len)
        endTag n
{-# INLINE endName #-}

{- | Same structure as the content loop of "Text.XML.Fast.Parser" (which
explains @entityBody@), writing records instead of building nodes.

Nested elements do not recurse: the loop carries the index @cur@ of the
innermost open element, finds its parent in the record when it closes,
and returns at the end tag of @base@.

Character data goes into the open text record, so that text is merged
across references and entity expansions without intermediate lists. The
builder's open-text slot holds that record's index, or -1 when there is
none; a text record is in one of these states:

  * none open: the next character data starts a record;
  * 'TagText' with an input offset: a zero-copy slice. Appending more
    moves it to the end of the side buffer first ('sideRun');
  * 'TagDeferredText': a run with references or CRs, left undecoded
    ('rawRun'). Before anything is appended, 'materialize' decodes it
    into the side buffer;
  * 'TagText' with a side offset, at the end of the side buffer: appended
    to in place.

Any other node closes the open record ('noText'). An entity expansion
can add text to the record before it, and leave one open after it.
Character data that decodes to nothing (references to empty entities)
opens no record, so it makes no node.
-}
content :: Builder s -> Bool -> Int -> STParser s ()
content b entityBody base = go base
  where
    go !cur = do
        t <- charData
        c0 <- peekByte
        if not entityBody && (c0 == 0x26 || c0 == 0x0D)
            then do
                -- a reference or CR: unless text is already open (after an entity
                -- expansion), keep the run as deferred text
                open <- liftST (readPrimArray (bState b) openTextSlot)
                if open == noOpenText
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
                        empty <- startTagEnd
                        if empty then liftST (closeElement b i) >> go cur else go i
                    MEndTag
                        | cur /= base -> do
                            endName b cur
                            parent <- liftST (closeAndGetParent b cur)
                            go parent
                        | entityBody -> failAt "end tag without matching start tag in entity replacement text"
                        | otherwise -> pure ()
                    MComment -> do
                        x <- comment
                        liftST (emitString b TagComment x)
                        go cur
                    MCData -> do
                        x <- cdataSection
                        liftST (emitString b TagCData x)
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
                                liftST (materialize b (envPlain env))
                                (env', cnt) <- enterEntity n txt
                                r <- liftST (runParserST (content b True cur <* entityEnd) env' cnt txt)
                                entityResult n r
                                go cur
            0x0D -> do
                lf <- lineEnd
                liftST (textCode b lf)
                go cur
            -1
                | entityBody && cur == base -> pure ()
                | otherwise -> failAt "unexpected end of input: unclosed element"
            _ -> failAt "illegal character in content"

{- | Continue a run of character data at top level that has reached a
reference or a CR: scan on through references and line ends without
decoding them, and store the run as a 'TagDeferredText' record (a slice
of the input, decoded on access), left open. References are still checked (declared, valid
characters, expansion limit). Stops before an entity reference whose
replacement text contains markup, which the caller expands.

@start@ is the input offset where the run began; @out@ whether the text
so far decodes to at least one character (a run of references to empty
entities makes no node). Kept out of line: the common case, text without
references, never gets here.
-}
rawRun :: Builder s -> Int -> Bool -> STParser s ()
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
        when out (liftST (emitDeferredText b start (B.length (bInput b) - here - start)))
{-# NOINLINE rawRun #-}

--------------------------------------------------------------------------------
-- Builder

data Builder s = Builder
    { bNodes :: MutVar s (MutablePrimArray s Int)
    , bSide :: MutVar s (MutableByteArray s)
    , bState :: MutablePrimArray s Int
    -- ^ counters, at 'nodesUsedSlot', 'openTextSlot' and 'sideUsedSlot'
    , bInput :: B.ByteString
    , bBase :: Int
    {- ^ address of the input buffer. Only used to read memory while
    parsing, when it is alive: flatparse's 'runParserST' holds the input
    (through 'Data.ByteString.Unsafe.unsafeUseAsCString') for the whole
    parse, including the parsing of entity replacement text. Outside of
    that it is only used for arithmetic, to tell slices of the input apart.
    -}
    }

{- | Once the prolog is read and the declarations are known, set the fields
of the environment kept for the compact DOM: the plain entities that
'materialize' decodes with ('envPlain'), and where the attribute names and
default values declared in the DTD that are not slices of the input are
stored ('envStored', by address and length), so that each is copied to
the side buffer once and not once per element it is added to. The strings
are those of the 'Env', alive for the whole parse, so an address cannot
be reused.
-}
prepareDecls :: Builder s -> Env -> ST s Env
prepareDecls b env
    | M.null (envEntities env) && M.null (envAttLists env) && M.null extra = pure env{envPlain = extra}
    | otherwise = do
        let declared = M.mapMaybe (\case InternalEntity t True -> Just t; _ -> Nothing) (envEntities env)
            -- the extra entities the document does not declare (see 'lookupGeneral')
            plain = M.union declared (M.difference extra (envEntities env))
            strs = [x | al <- M.elems (envAttLists env), Attribute n v <- toList (alDefaults al), x <- [n, v]]
            store known x
                | B.null x || inputSlice b x || M.member (addressKey x) known = pure known
                | otherwise = do
                    StrRef ref <- strRef b x
                    pure (M.insert (addressKey x) ref known)
        stored <- foldM store M.empty strs
        pure env{envPlain = plain, envStored = stored}
  where
    -- the same map (a 'coerce' of 'EntityText'), not a converted one
    extra = coerce (optExtraEntities (envOpts env)) :: M.Map B.ByteString B.ByteString

addressKey :: B.ByteString -> (Int, Int)
addressKey (BI.BS fp len) = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr, len)

-- | Whether a string is a slice of the input.
inputSlice :: Builder s -> B.ByteString -> Bool
inputSlice b (BI.BS fp len) = p >= bBase b && p + len <= bBase b + B.length (bInput b)
  where
    p = unsafeForeignPtrToPtr fp `minusPtr` nullPtr

-- | Slots of 'bState': words of the node array in use.
nodesUsedSlot :: Int
nodesUsedSlot = 0

{- | Slots of 'bState': the index of the open text record, which more
character data extends, or 'noOpenText' (see 'content').
-}
openTextSlot :: Int
openTextSlot = 1

-- | Slots of 'bState': bytes of the side buffer in use.
sideUsedSlot :: Int
sideUsedSlot = 2

noOpenText :: Int
noOpenText = -1

newBuilder :: B.ByteString -> ST s (Builder s)
newBuilder bs = do
    -- about one word per four input bytes fits typical markup without a resize
    nodes <- newPrimArray (max 64 (B.length bs `div` 4))
    side <- newByteArray 256
    st <- newPrimArray 3
    writePrimArray st nodesUsedSlot 0
    writePrimArray st openTextSlot noOpenText
    writePrimArray st sideUsedSlot 0
    nv <- newMutVar nodes
    sv <- newMutVar side
    let BI.BS fp _ = bs
    pure (Builder nv sv st bs (unsafeForeignPtrToPtr fp `minusPtr` nullPtr))

{- | Reserve @k@ words; returns the array and the index of the first one.
Growing replaces the array: an array read before a call is stale after it
(indices stay valid).
-}
reserve :: Builder s -> Int -> ST s (MutablePrimArray s Int, Int)
reserve b k = do
    arr <- readMutVar (bNodes b)
    used <- readPrimArray (bState b) nodesUsedSlot
    cap <- getSizeofMutablePrimArray arr
    arr' <-
        if used + k <= cap
            then pure arr
            else do
                a <- resizeMutablePrimArray arr (max (used + k) (2 * cap))
                writeMutVar (bNodes b) a
                pure a
    writePrimArray (bState b) nodesUsedSlot (used + k)
    pure (arr', used)
{-# INLINE reserve #-}

{- | The offset of a string: its position in the input if it is a slice of
it, otherwise a copy in the side buffer.
-}
strRef :: Builder s -> B.ByteString -> ST s StrRef
strRef = strRefKnown M.empty
{-# INLINE strRef #-}

-- | 'strRef', reusing a string already stored ('envStored').
strRefKnown :: M.Map (Int, Int) Int -> Builder s -> B.ByteString -> ST s StrRef
strRefKnown known b bs@(BI.BS fp len)
    | len == 0 = pure (inputRef 0)
    | p >= bBase b && p + len <= bBase b + B.length (bInput b) = pure (inputRef (p - bBase b))
    | otherwise = storeString known b bs
  where
    p = unsafeForeignPtrToPtr fp `minusPtr` nullPtr
{-# INLINE strRefKnown #-}

-- | A string that is not a slice of the input: reuse it or copy it.
storeString :: M.Map (Int, Int) Int -> Builder s -> B.ByteString -> ST s StrRef
storeString known b bs@(BI.BS fp len) =
    case if M.null known then Nothing else M.lookup (unsafeForeignPtrToPtr fp `minusPtr` nullPtr, len) known of
        Just ref -> pure (StrRef ref)
        Nothing -> do
            used <- readPrimArray (bState b) sideUsedSlot
            side <- ensureSide b (used + len)
            copyIn side used bs
            writePrimArray (bState b) sideUsedSlot (used + len)
            pure (sideRef used)
{-# NOINLINE storeString #-}

{- | Make sure the side buffer can hold @need@ bytes. Like 'reserve', this
can replace the buffer.
-}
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
    prev <- readPrimArray (bState b) openTextSlot
    used <- readPrimArray (bState b) sideUsedSlot
    if prev == noOpenText
        then do
            _ <- ensureSide b (used + k)
            (arr, i) <- reserve b 3
            writePrimArray arr i TagText
            writeRef arr (i + 1) (sideRef used)
            writePrimArray arr (i + 2) k
            writePrimArray (bState b) openTextSlot i
            writePrimArray (bState b) sideUsedSlot (used + k)
            pure used
        else do
            arr <- readMutVar (bNodes b)
            ref <- readRef arr (prev + 1)
            len <- readPrimArray arr (prev + 2)
            if inSide ref && sidePosition ref + len == used
                then do
                    _ <- ensureSide b (used + k)
                    writePrimArray arr (prev + 2) (len + k)
                    writePrimArray (bState b) sideUsedSlot (used + k)
                    pure used
                else do
                    side <- ensureSide b (used + len + k)
                    if inSide ref
                        then copyMutableByteArray side used side (sidePosition ref) len
                        else copyIn side used (BU.unsafeTake len (BU.unsafeDrop (inputOffsetOf ref) (bInput b)))
                    writeRef arr (prev + 1) (sideRef used)
                    writePrimArray arr (prev + 2) (len + k)
                    writePrimArray (bState b) sideUsedSlot (used + len + k)
                    pure (used + len)

{- | Append character data: a slice of the input stays a zero-copy reference
as long as it is the whole text node.
-}
textBS :: Builder s -> B.ByteString -> ST s ()
textBS b t@(BI.BS fp len)
    | len == 0 = pure ()
    | otherwise = do
        prev <- readPrimArray (bState b) openTextSlot
        let p = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr) - bBase b
            inInput = p >= 0 && p + len <= B.length (bInput b)
        if prev == noOpenText && inInput
            then do
                (arr, i) <- reserve b 3
                writePrimArray arr i TagText
                writeRef arr (i + 1) (inputRef p)
                writePrimArray arr (i + 2) len
                writePrimArray (bState b) openTextSlot i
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

-- | Record a run of character data found by 'rawRun', and leave it open.
emitDeferredText :: Builder s -> Int -> Int -> ST s ()
emitDeferredText b off len
    | len == 0 = pure ()
    | otherwise = do
        (arr, i) <- reserve b 3
        writePrimArray arr i TagDeferredText
        writeRef arr (i + 1) (inputRef off)
        writePrimArray arr (i + 2) len
        writePrimArray (bState b) openTextSlot i
{-# INLINE emitDeferredText #-}

{- | If the open text record is deferred, decode it into the side buffer so
that more text can be appended to it.
-}
materialize :: Builder s -> M.Map B.ByteString B.ByteString -> ST s ()
materialize b simple = do
    prev <- readPrimArray (bState b) openTextSlot
    unless (prev == noOpenText) do
        arr <- readMutVar (bNodes b)
        tag <- readPrimArray arr prev
        when (tag == TagDeferredText) do
            -- deferred text is always a slice of the input
            ref <- readRef arr (prev + 1)
            len <- readPrimArray arr (prev + 2)
            let t = decodeRaw simple (BU.unsafeTake len (BU.unsafeDrop (inputOffsetOf ref) (bInput b)))
            o <- strRef b t
            arr' <- readMutVar (bNodes b)
            writePrimArray arr' prev TagText
            writeRef arr' (prev + 1) o
            writePrimArray arr' (prev + 2) (B.length t)

-- | Close the open text record, if any: the next character data starts a new one.
noText :: Builder s -> ST s ()
noText b = writePrimArray (bState b) openTextSlot noOpenText
{-# INLINE noText #-}

emitString :: Builder s -> Int -> B.ByteString -> ST s ()
emitString b tag s = do
    off <- strRef b s
    (arr, i) <- reserve b 3
    writePrimArray arr i tag
    writeRef arr (i + 1) off
    writePrimArray arr (i + 2) (B.length s)
    noText b

emitPI :: Builder s -> DOM.Instruction -> ST s ()
emitPI b (DOM.Instruction t d) = do
    o1 <- strRef b t
    o2 <- strRef b d
    (arr, i) <- reserve b 5
    writePrimArray arr i TagPI
    writeRef arr (i + 1) o1
    writePrimArray arr (i + 2) (B.length t)
    writeRef arr (i + 3) o2
    writePrimArray arr (i + 4) (B.length d)
    noText b

{- | Write the record of an element with these attributes. Strings in
@known@ ('envStored') are not copied again.
-}
openElement :: Builder s -> M.Map (Int, Int) Int -> B.ByteString -> [Attribute] -> Int -> ST s Int
openElement b known n as parent = do
    no <- strRef b n
    let k = length as
    (arr0, i) <- reserve b (5 + 4 * k)
    writePrimArray arr0 i TagElement
    writeRef arr0 (i + 1) no
    writePrimArray arr0 (i + 2) (B.length n)
    writePrimArray arr0 (i + 3) k
    writePrimArray arr0 (i + 4) parent
    let go _ [] = pure ()
        go j (Attribute an av : rest) = do
            ao <- strRefKnown known b an
            vo <- strRefKnown known b av
            arr <- readMutVar (bNodes b)
            writeRef arr j ao
            writePrimArray arr (j + 1) (B.length an)
            writeRef arr (j + 2) vo
            writePrimArray arr (j + 3) (B.length av)
            go (j + 4) rest
    go (i + 5) as
    noText b
    pure i
{-# INLINE openElement #-}

{- | Append an attribute to element @i@, which must be the last record (so
the attribute lands right after the ones before it).
-}
addAttr :: Builder s -> Int -> B.ByteString -> B.ByteString -> ST s ()
addAttr b i an av = do
    ao <- strRef b an
    vo <- strRef b av
    (arr, j) <- reserve b 4
    writeRef arr j ao
    writePrimArray arr (j + 1) (B.length an)
    writeRef arr (j + 2) vo
    writePrimArray arr (j + 3) (B.length av)
    k <- readPrimArray arr (i + 3)
    writePrimArray arr (i + 3) (k + 1)
{-# INLINE addAttr #-}

{- | Reject duplicate attribute names of element @i@, reporting the same
name as 'startTagAttrs' would (the first one that is repeated later).
-}
checkAttrs :: Builder s -> Int -> STParser s ()
checkAttrs b i = do
    r <- liftST do
        arr <- readMutVar (bNodes b)
        count <- readPrimArray arr (i + 3)
        let nameAt a = (,) <$> readRef arr (attrIndex i a) <*> readPrimArray arr (attrIndex i a + 1)
            -- compare every pair, without building any strings
            quadratic a
                | a >= count - 1 = pure Nothing
                | otherwise = do
                    (o1, l1) <- nameAt a
                    let later c
                            | c >= count = quadratic (a + 1)
                            | otherwise = do
                                (o2, l2) <- nameAt c
                                same <- if l1 /= l2 then pure False else sameBytes b o1 o2 l1
                                if same then Just <$> stored b o1 l1 else later (c + 1)
                    later (a + 1)
            viaSet = do
                names <- mapM (\a -> nameAt a >>= uncurry (stored b)) [0 .. count - 1]
                pure (firstRepeated names)
        if
            | count < 2 -> pure Nothing
            | count <= smallAttrLimit -> quadratic 0
            | otherwise -> viaSet
    case r of
        Nothing -> pure ()
        Just d -> failAt ("duplicate attribute '" ++ BC.unpack d ++ "'")

-- | Byte @j@ of a stored string.
byteAt :: Builder s -> StrRef -> Int -> ST s Word8
byteAt b ref j
    | inSide ref = do
        side <- readMutVar (bSide b)
        readByteArray side (sidePosition ref + j)
    | otherwise = pure (BU.unsafeIndex (bInput b) (inputOffsetOf ref + j))
{-# INLINE byteAt #-}

-- | Whether two stored strings of length @len@ are equal.
sameBytes :: Builder s -> StrRef -> StrRef -> Int -> ST s Bool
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
stored :: Builder s -> StrRef -> Int -> ST s B.ByteString
stored b ref len
    | not (inSide ref) = pure (BU.unsafeTake len (BU.unsafeDrop (inputOffsetOf ref) (bInput b)))
    | otherwise = do
        side <- readMutVar (bSide b)
        unsafeIOToST $ BI.create len \ptr ->
            unsafeSTToIO (copyMutableByteArrayToPtr ptr side (sidePosition ref) len)

-- | Close element @i@: slot 4 changes from its parent to the end of its subtree.
closeElement :: Builder s -> Int -> ST s ()
closeElement b i = do
    used <- readPrimArray (bState b) nodesUsedSlot
    arr <- readMutVar (bNodes b)
    writePrimArray arr (i + 4) used
    noText b
{-# INLINE closeElement #-}

-- | 'closeElement', returning the parent that slot 4 held until then.
closeAndGetParent :: Builder s -> Int -> ST s Int
closeAndGetParent b i = do
    arr <- readMutVar (bNodes b)
    parent <- readPrimArray arr (i + 4)
    used <- readPrimArray (bState b) nodesUsedSlot
    writePrimArray arr (i + 4) used
    noText b
    pure parent
{-# INLINE closeAndGetParent #-}

finish :: Builder s -> Prolog -> [Misc] -> Env -> ST s Document
finish b pro epi env = do
    arr <- readMutVar (bNodes b)
    used <- readPrimArray (bState b) nodesUsedSlot
    shrinkMutablePrimArray arr used
    nodes <- unsafeFreezePrimArray arr
    sideLen <- readPrimArray (bState b) sideUsedSlot
    side <-
        if sideLen == 0
            then pure B.empty
            else do
                mba <- readMutVar (bSide b)
                unsafeIOToST $ BI.create sideLen \ptr -> unsafeSTToIO (copyMutableByteArrayToPtr ptr mba 0 sideLen)
    pure (Document (bInput b) side nodes pro epi (envPlain env))

--------------------------------------------------------------------------------
-- Access

root :: Document -> Node
root d = Node d 0

prolog :: Document -> Prolog
prolog = cdProlog

-- | Comments and processing instructions after the root element.
epilog :: Document -> [Misc]
epilog = cdEpilog

-- | Word @j@ of the node array.
at :: Document -> Int -> Int
at d = indexPrimArray (cdNodes d)
{-# INLINE at #-}

-- | The string reference in slot @i@.
refAt :: Document -> Int -> StrRef
refAt d i = StrRef (at d i)
{-# INLINE refAt #-}

-- | A stored string, from its reference and length.
str :: Document -> StrRef -> Int -> B.ByteString
str d ref len
    | inSide ref = BU.unsafeTake len (BU.unsafeDrop (sidePosition ref) (cdSide d))
    | otherwise = BU.unsafeTake len (BU.unsafeDrop (inputOffsetOf ref) (cdInput d))
{-# INLINE str #-}

kind :: Node -> NodeKind
kind (Node d i) = case at d i of
    TagElement -> ElementNode
    TagCData -> CDataNode
    TagComment -> CommentNode
    TagPI -> InstructionNode
    _ -> TextNode

isElement :: Node -> Bool
isElement (Node d i) = at d i == TagElement
{-# INLINE isElement #-}

{- | The name of an element, or the target of a processing instruction;
empty for other nodes. A slice of the input, except for elements from
entity replacement text: see "Text.XML.Fast#memory".
-}
name :: Node -> B.ByteString
name (Node d i)
    | t == TagElement || t == TagPI = str d (refAt d (i + 1)) (at d (i + 2))
    | otherwise = B.empty
  where
    t = at d i

{- | The content of a text, CDATA or comment node, or the data of a
processing instruction; empty for elements (see 'textContent'). Text that
contains references or carriage returns is usually stored undecoded and
then decoded into a new string on each call. Anything else is a slice of
the input, or of the buffer of strings decoded while parsing (text next
to entities containing markup, say). See "Text.XML.Fast#memory".
-}
text :: Node -> B.ByteString
text (Node d i)
    | t == TagElement = B.empty
    | t == TagPI = str d (refAt d (i + 3)) (at d (i + 4))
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

-- | The string of a text, deferred text, CDATA or comment record.
textAt :: Document -> Int -> B.ByteString
textAt d j
    | at d j == TagDeferredText = decodeRaw (cdEntities d) s
    | otherwise = s
  where
    s = str d (refAt d (j + 1)) (at d (j + 2))

{- | The attributes of an element, in document order. Names and values are
slices of the input, or of a buffer of values decoded while parsing: see
"Text.XML.Fast#memory".
-}
attributes :: Node -> [Attribute]
attributes (Node d i)
    | at d i /= TagElement = []
    | otherwise =
        [ Attribute (str d (refAt d j) (at d (j + 1))) (str d (refAt d (j + 2)) (at d (j + 3)))
        | k <- [0 .. at d (i + 3) - 1]
        , let j = attrIndex i k
        ]

-- | The value of an attribute of an element, shared like 'attributes'.
attr :: B.ByteString -> Node -> Maybe B.ByteString
attr n (Node d i)
    | at d i /= TagElement = Nothing
    | otherwise = go 0
  where
    count = at d (i + 3)
    go k
        | k >= count = Nothing
        | otherwise =
            let j = attrIndex i k
             in if at d (j + 1) == B.length n && str d (refAt d j) (at d (j + 1)) == n
                    then Just (str d (refAt d (j + 2)) (at d (j + 3)))
                    else go (k + 1)

-- | The index of the first child of the element record at @i@.
firstChild :: Document -> Int -> Int
firstChild d i = attrIndex i (at d (i + 3))
{-# INLINE firstChild #-}

-- | The index just past the subtree of the element record at @i@.
subtreeEnd :: Document -> Int -> Int
subtreeEnd d i = at d (i + 4)
{-# INLINE subtreeEnd #-}

-- | Index of the record after this node's subtree.
next :: Document -> Int -> Int
next d i = case at d i of
    TagElement -> subtreeEnd d i
    TagPI -> i + 5
    _ -> i + 3
{-# INLINE next #-}

-- | All child nodes.
children :: Node -> [Node]
children (Node d i)
    | at d i /= TagElement = []
    | otherwise = go (firstChild d i)
  where
    end = subtreeEnd d i
    go j
        | j >= end = []
        | otherwise = Node d j : go (next d j)

{- | The child elements: equivalent to @'filter' 'isElement' . 'children'@,
but skips the text, CDATA, comment and processing-instruction records
without building a node for each.
-}
childElements :: Node -> [Node]
childElements (Node d i)
    | at d i /= TagElement = []
    | otherwise = go (firstChild d i)
  where
    end = subtreeEnd d i
    go j
        | j >= end = []
        | at d j == TagElement = Node d j : go (subtreeEnd d j)
        | otherwise = go (next d j)

childrenNamed :: B.ByteString -> Node -> [Node]
childrenNamed n = filter (\c -> name c == n) . childElements

child :: B.ByteString -> Node -> Maybe Node
child n e = case childrenNamed n e of
    (c : _) -> Just c
    [] -> Nothing

{- | All descendant elements in document order (excluding the node itself).
A linear scan of the node array.
-}
descendants :: Node -> [Node]
descendants (Node d i)
    | at d i /= TagElement = []
    | otherwise = go (firstChild d i)
  where
    end = subtreeEnd d i
    go j
        | j >= end = []
        | at d j == TagElement = Node d j : go (firstChild d j)
        | otherwise = go (next d j)

descendantsNamed :: B.ByteString -> Node -> [Node]
descendantsNamed n = filter ((== n) . name) . descendants

{- | Concatenated text and CDATA of all descendants. Decodes deferred text
straight into the result. For an element, always a new string of its own,
built on each call.
-}
textContent :: Node -> B.ByteString
textContent nd@(Node d i)
    | at d i /= TagElement = text nd
    | otherwise = case BI.unsafeCreateUptoN' bound fill of
        (out, True) -> out
        (_, False) -> B.concat (pieces first)
  where
    first = firstChild d i
    end = subtreeEnd d i
    isText t = t == TagText || t == TagCData || t == TagDeferredText
    -- decoding never makes a deferred record longer, except through declared
    -- entities (then 'fill' gives up and the pieces are concatenated)
    bound = go first 0
      where
        go !j !acc
            | j >= end = acc
            | isText t = go (j + 3) (acc + at d (j + 2))
            | t == TagElement = go (firstChild d j) acc
            | otherwise = go (next d j) acc
          where
            t = at d j
    fill :: Ptr Word8 -> IO (Int, Bool)
    fill dst = go first 0
      where
        go !j !o
            | j >= end = pure (o, True)
            | t == TagDeferredText = do
                n <- decodeInto (str d (refAt d (j + 1)) (at d (j + 2))) (dst `plusPtr` o)
                if n < 0 then pure (o, False) else go (j + 3) (o + n)
            | isText t = do
                let s' = str d (refAt d (j + 1)) (at d (j + 2))
                BU.unsafeUseAsCStringLen s' \(p, l) -> copyBytes (dst `plusPtr` o) (castPtr p) l
                go (j + 3) (o + B.length s')
            | t == TagElement = go (firstChild d j) o
            | otherwise = go (next d j) o
          where
            t = at d j
    pieces j
        | j >= end = []
        | isText t = let !x = textAt d j in x : pieces (j + 3)
        | t == TagElement = pieces (firstChild d j)
        | otherwise = pieces (next d j)
      where
        t = at d j

{- | 'textContent' as 'T.Text', without validating it again (see 'textT').
For an element, a new string of its own.
-}
textContentT :: Node -> T.Text
textContentT = utf8Text . textContent

-- | Convert to the ordinary DOM. Only valid for element nodes.
toElement :: Node -> DOM.Element
toElement nd = DOM.Element (name nd) (attributes nd) (map toNode (children nd))

{- $patterns
Read-only patterns for taking nodes apart, as with the ordinary DOM's
constructors. They cannot build nodes: a 'Node' is a position in the
document's array.

@
prices :: C.Node -> [ByteString]
prices (C.Elem \"book\" _ es) = [t | C.Element \"price\" _ [C.Text t] <- es]
prices _ = []
@

The fields are lazy, and each is computed when it is demanded: matching
an element by name does not look at its attributes or children, and
deferred text (see 'text') is decoded only when its bytes are needed. In
optimised builds GHC removes the intermediate value the patterns go
through, so a walk written with them allocates the same as one written
with the accessors.

'Element' binds all children ('children'), 'Elem' only the child
elements ('childElements'), so that whitespace between elements does not
get in the way of list patterns. Use one of the two throughout a match:
the exhaustiveness checker treats them as separate sets of patterns, and
mixing them can leave cases unmatched (an element with only text matches
neither @'Element' _ _ []@ nor @'Elem' _ _ (_ : _)@).

The patterns clash with the ordinary DOM's constructors, so import this
module qualified. Using them as @C.Element@ needs no extension; to name
them in an import list, enable @PatternSynonyms@:

@
import Text.XML.Fast.Compact qualified as C (Node, pattern Element, pattern Text)
@
-}

{- | What a node is, for the patterns. Lazy fields: a match computes only
the fields it uses.
-}
data View
    = -- name, attributes, children, child elements
      ViewElement ~B.ByteString ~[Attribute] ~[Node] ~[Node]
    | ViewText ~B.ByteString
    | ViewCData ~B.ByteString
    | ViewComment ~B.ByteString
    | ViewInstruction ~B.ByteString ~B.ByteString

view :: Node -> View
view nd = case kind nd of
    ElementNode -> ViewElement (name nd) (attributes nd) (children nd) (childElements nd)
    TextNode -> ViewText (text nd)
    CDataNode -> ViewCData (text nd)
    CommentNode -> ViewComment (text nd)
    InstructionNode -> ViewInstruction (name nd) (text nd)
{-# INLINE view #-}

{- | An element: its name, attributes and all children, text and the other
nodes included. See 'Elem' for the child elements only.
-}
pattern Element :: B.ByteString -> [Attribute] -> [Node] -> Node
pattern Element n as cs <- (view -> ViewElement n as cs _)

{- | An element: its name, attributes and child elements only, without the
text, CDATA, comment and processing-instruction children that 'Element'
binds.
-}
pattern Elem :: B.ByteString -> [Attribute] -> [Node] -> Node
pattern Elem n as es <- (view -> ViewElement n as _ es)

-- | A text node. Deferred text is decoded when the bytes are demanded.
pattern Text :: B.ByteString -> Node
pattern Text t <- (view -> ViewText t)

-- | A CDATA section's content.
pattern CData :: B.ByteString -> Node
pattern CData t <- (view -> ViewCData t)

-- | A comment's content.
pattern Comment :: B.ByteString -> Node
pattern Comment t <- (view -> ViewComment t)

-- | A processing instruction: its target and data.
pattern Instruction :: B.ByteString -> B.ByteString -> Node
pattern Instruction target content <- (view -> ViewInstruction target content)

{-# COMPLETE Element, Text, CData, Comment, Instruction #-}
{-# COMPLETE Elem, Text, CData, Comment, Instruction #-}

toNode :: Node -> DOM.Node
toNode nd = case kind nd of
    ElementNode -> DOM.NodeElement (toElement nd)
    TextNode -> DOM.NodeText (text nd)
    CDataNode -> DOM.NodeCData (text nd)
    CommentNode -> DOM.NodeComment (text nd)
    InstructionNode -> DOM.NodeInstruction (DOM.Instruction (name nd) (text nd))

toDocument :: Document -> DOM.Document
toDocument d = DOM.Document (cdProlog d) (toElement (root d)) (cdEpilog d)
