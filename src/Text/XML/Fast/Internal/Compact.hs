{-# LANGUAGE PatternSynonyms #-}

{- | How the compact DOM is stored, and the buffers it is built in. This is
for "Text.XML.Fast.Compact" and for the package @fast-html@, which makes the
same trees. What it exports, and the layout of the array below, change only
in a major release: @fast-html@ works with all versions in between.
-}
module Text.XML.Fast.Internal.Compact (
    -- * Representation
    Document (..),
    Node (..),
    pattern TagElement,
    pattern TagText,
    pattern TagCData,
    pattern TagComment,
    pattern TagPI,
    pattern TagDeferredText,
    attrIndex,

    -- * References to strings
    StrRef (..),
    inputRef,
    sideRef,
    inSide,
    inputOffsetOf,
    sidePosition,
    readRef,
    writeRef,
    stringAt,
    str,

    -- * Buffers
    Builder (..),
    newBuilder,
    nodesUsedSlot,
    openTextSlot,
    sideUsedSlot,
    noOpenText,
    reserve,
    strRef,
    strRefKnown,
    inputSlice,
    inputOffset,
    ensureSide,
    copyIn,
    byteAt,
    sameBytes,
    stored,
    frozenSide,
) where

import Control.Monad.ST (ST)
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Map.Strict qualified as M
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Word (Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr, nullPtr)

import Text.XML.Fast.Types (Misc, Prolog)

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

-- | A string in this input or side buffer, from its reference and length.
stringAt :: B.ByteString -> B.ByteString -> StrRef -> Int -> B.ByteString
stringAt input side ref len
    | inSide ref = BU.unsafeTake len (BU.unsafeDrop (sidePosition ref) side)
    | otherwise = BU.unsafeTake len (BU.unsafeDrop (inputOffsetOf ref) input)
{-# INLINE stringAt #-}

-- | A stored string, from its reference and length.
str :: Document -> StrRef -> Int -> B.ByteString
str d = stringAt (cdInput d) (cdSide d)
{-# INLINE str #-}

--------------------------------------------------------------------------------
-- Buffers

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

-- | The input offset of a slice of the input.
inputOffset :: Builder s -> B.ByteString -> Int
inputOffset b (BI.BS fp _) = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr) - bBase b
{-# INLINE inputOffset #-}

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

-- | The side buffer as it is now, as an immutable copy.
frozenSide :: Builder s -> ST s B.ByteString
frozenSide b = do
    sideLen <- readPrimArray (bState b) sideUsedSlot
    if sideLen == 0
        then pure B.empty
        else do
            mba <- readMutVar (bSide b)
            unsafeIOToST $ BI.create sideLen \ptr -> unsafeSTToIO (copyMutableByteArrayToPtr ptr mba 0 sideLen)
