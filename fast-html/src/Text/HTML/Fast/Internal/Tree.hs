{-# LANGUAGE PatternSynonyms #-}

{- | The tree while it is being built, in the manner of the compact DOM of
@fast-xml@: one array of numbers, in the order in which the nodes are made,
with strings as references to the input. HTML has rules that move nodes that
are in the tree already, so unlike there, nodes have links to those around
them. 'compact' writes them out in the order of the document.
-}
module Text.HTML.Fast.Internal.Tree (
    Tree,
    newTree,

    -- * Names
    atomFor,
    existingAtom,
    atomName,

    -- * Elements
    El (..),
    none,
    newElement,
    addAttribute,
    dropRepeats,
    copyElement,
    addLater,
    elTag,
    elNamespace,
    elName,
    setKind,
    attributesOf,
    renameAttributes,
    position,
    setPosition,
    parentOf,

    -- * Changing the tree
    Place (..),
    place,
    placeText,
    placeNote,
    detach,
    moveKids,

    -- * The result
    compact,
    freeze,
) where

import Control.Exception (AsyncException (HeapOverflow), throw)
import Control.Monad (unless, when)
import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.Foldable (for_)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as M
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Primitive.SmallArray
import Data.Set qualified as S
import Foreign.Storable (sizeOf)

import Text.HTML.Fast.Internal.Foreign (Namespace (..))
import Text.HTML.Fast.Internal.Lexer (Raw (..), rawName)
import Text.HTML.Fast.Internal.Tag
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.Internal.Compact
import Text.XML.Fast.Types (Attribute (..), Element (..), Instruction (..), Misc (..), Prolog)
import Text.XML.Fast.Types qualified as DOM

data Tree s = Tree
    { buffers :: !(Builder s)
    , atomRefs :: !(MutVar s (MutablePrimArray s Int))
    -- ^ where the name of each 'Atom' is, and its length, or -1 for one not used so far
    , otherAtoms :: !(MutVar s (M.Map B.ByteString Atom))
    -- ^ those from 'knownAtoms' on
    , compactSize :: !(MutablePrimArray s Int)
    -- ^ one number: what 'compact' takes at most
    , later :: !(MutVar s (IM.IntMap Later))
    -- ^ by element
    }

-- | Attributes from later tags for the same element.
data Later = Later
    { laterAttributes :: ![Attribute]
    -- ^ the last one first
    , allNames :: !(S.Set B.ByteString)
    -- ^ of these, and of those of the start tag
    }

newTree :: B.ByteString -> ST s (Tree s)
newTree s = do
    refs <- newPrimArray (2 * knownAtoms)
    setPrimArray refs 0 (2 * knownAtoms) (-1)
    size <- newPrimArray 1
    writePrimArray size 0 0
    Tree <$> newBuilder s <*> newMutVar refs <*> newMutVar M.empty <*> pure size <*> newMutVar IM.empty

--------------------------------------------------------------------------------
-- Records
--
-- Each starts with these:
--
--   0  the kind, as in the compact DOM
--   1  the parent           \
--   2  the sibling before it | -1 if there is none
--   3  the sibling after it /
--
-- and goes on with
--
--   text and comments            4 offset, 5 length
--   processing instructions      4 and 5 of the target, 6 and 7 of the rest
--   elements                     4 to 10, as named below, and the attributes
--
-- No text is ever joined to the text next to it, as what is between two texts
-- can move away later anyhow: 'textRun' does that in the end.

parentSlot, prevSlot, nextSlot, stringSlot :: Int
parentSlot = 1
prevSlot = 2
nextSlot = 3
stringSlot = 4

nameSlot, kindSlot, firstSlot, lastSlot, positionSlot, attributesSlot, countSlot, elementSize :: Int
nameSlot = 4
-- | The tag and the namespace.
kindSlot = 5
-- | The first and the last child.
firstSlot = 6
lastSlot = 7
-- | Where it is on the stack of open elements, or -1.
positionSlot = 8
{- | Where its attributes are, four numbers each, as in the compact DOM: right
after it, unless it is a copy of another element, or got more of them later.
-}
attributesSlot = 9
countSlot = 10
elementSize = 11

-- | The index of its record.
newtype El = El Int
    deriving (Eq)

none :: El
none = El (-1)

readSlot :: Tree s -> El -> Int -> ST s Int
readSlot t (El i) k = readMutVar (bNodes (buffers t)) >>= \arr -> readPrimArray arr (i + k)
{-# INLINE readSlot #-}

writeSlot :: Tree s -> El -> Int -> Int -> ST s ()
writeSlot t (El i) k x = readMutVar (bNodes (buffers t)) >>= \arr -> writePrimArray arr (i + k) x
{-# INLINE writeSlot #-}

willTake :: Tree s -> Int -> ST s ()
willTake t k = readPrimArray (compactSize t) 0 >>= writePrimArray (compactSize t) 0 . min tooLarge . (+ k)
{-# INLINE willTake #-}

-- | More than an array can have: its size in bytes has to be an 'Int' too.
tooLarge :: Int
tooLarge = maxBound `quot` sizeOf (0 :: Int)

--------------------------------------------------------------------------------
-- Names

-- | The number of a name, which gets one if it has none.
atomFor :: Tree s -> Raw -> ST s Atom
atomFor t raw@(Raw changes n)
    | a /= noAtom = do
        refs <- readMutVar (atomRefs t)
        len <- readPrimArray refs (2 * index a + 1)
        when (len < 0) (setName t a (if changes then knownName a else n))
        pure a
    | otherwise = do
        others <- readMutVar (otherAtoms t)
        case M.lookup name others of
            Just x -> pure x
            Nothing -> do
                let new = Atom (knownAtoms + M.size others)
                writeMutVar (otherAtoms t) (M.insert name new others)
                setName t new name
                pure new
  where
    name = rawName raw
    a = knownAtom name

-- | The number of a name, or 'noAtom' if no element has it so far.
existingAtom :: Tree s -> Raw -> ST s Atom
existingAtom t raw
    | a /= noAtom = pure a
    | otherwise = M.findWithDefault noAtom name <$> readMutVar (otherAtoms t)
  where
    name = rawName raw
    a = knownAtom name

index :: Atom -> Int
index (Atom a) = a

setName :: Tree s -> Atom -> B.ByteString -> ST s ()
setName t (Atom a) n = do
    refs <- readMutVar (atomRefs t)
    size <- getSizeofMutablePrimArray refs
    refs' <-
        if 2 * a < size
            then pure refs
            else do
                bigger <- resizeMutablePrimArray refs (2 * size)
                setPrimArray bigger size size (-1)
                writeMutVar (atomRefs t) bigger
                pure bigger
    ref <- strRef (buffers t) n
    writeRef refs' (2 * a) ref
    writePrimArray refs' (2 * a + 1) (B.length n)

-- | The name of an element that there is.
atomName :: Tree s -> Atom -> ST s B.ByteString
atomName t (Atom a) = do
    refs <- readMutVar (atomRefs t)
    ref <- readRef refs (2 * a)
    stored (buffers t) ref =<< readPrimArray refs (2 * a + 1)

--------------------------------------------------------------------------------
-- Elements

-- | An HTML element without attributes, which is nowhere so far.
newElement :: Tree s -> Atom -> ST s El
newElement t a = do
    (arr, i) <- reserve (buffers t) elementSize
    writePrimArray arr i TagElement
    writePrimArray arr (i + parentSlot) (-1)
    writePrimArray arr (i + prevSlot) (-1)
    writePrimArray arr (i + nextSlot) (-1)
    writePrimArray arr (i + nameSlot) (index a)
    writePrimArray arr (i + kindSlot) (kindOf HTML (tagOf a))
    writePrimArray arr (i + firstSlot) (-1)
    writePrimArray arr (i + lastSlot) (-1)
    writePrimArray arr (i + positionSlot) (-1)
    writePrimArray arr (i + attributesSlot) (i + elementSize)
    writePrimArray arr (i + countSlot) 0
    willTake t 5
    pure (El i)

-- | Add one to the element that was made last.
addAttribute :: Tree s -> El -> B.ByteString -> B.ByteString -> ST s ()
addAttribute t (El i) n v = do
    writeAttribute t n v
    arr <- readMutVar (bNodes (buffers t))
    count <- readPrimArray arr (i + countSlot)
    writePrimArray arr (i + countSlot) (count + 1)
{-# INLINE addAttribute #-}

writeAttribute :: Tree s -> B.ByteString -> B.ByteString -> ST s ()
writeAttribute t !n !v = do
    nameAt <- strRef (buffers t) n
    valueAt <- strRef (buffers t) v
    (arr, j) <- reserve (buffers t) 4
    writeRef arr j nameAt
    writePrimArray arr (j + 1) (B.length n)
    writeRef arr (j + 2) valueAt
    writePrimArray arr (j + 3) (B.length v)
    willTake t 4
{-# INLINE writeAttribute #-}

-- | Of attributes with the same name, keep only the first.
dropRepeats :: Tree s -> El -> ST s ()
dropRepeats t e@(El i) = do
    count <- readSlot t e countSlot
    when (count > 1) do
        arr <- readMutVar (bNodes (buffers t))
        let start = i + elementSize
            at k = start + 4 * k
            same k j = do
                len <- readPrimArray arr (at k + 1)
                len' <- readPrimArray arr (at j + 1)
                if len /= len'
                    then pure False
                    else do
                        a <- readRef arr (at k)
                        b <- readRef arr (at j)
                        sameBytes (buffers t) a b len
            -- the first @kept@ are all different
            pairwise kept k
                | k >= count = pure kept
                | otherwise = do
                    let repeated j
                            | j >= kept = pure False
                            | otherwise = same k j >>= \s -> if s then pure True else repeated (j + 1)
                    r <- repeated 0
                    if r then pairwise kept (k + 1) else keep kept k >> pairwise (kept + 1) (k + 1)
            -- so that a tag with very many attributes takes no quadratic time
            throughSet seen kept k
                | k >= count = pure kept
                | otherwise = do
                    ref <- readRef arr (at k)
                    n <- stored (buffers t) ref =<< readPrimArray arr (at k + 1)
                    if n `S.member` seen
                        then throughSet seen kept (k + 1)
                        else keep kept k >> throughSet (S.insert n seen) (kept + 1) (k + 1)
            keep to from = when (to /= from) (copyMutablePrimArray arr (at to) arr (at from) 4)
        kept <- if count <= 12 then pairwise 0 0 else throughSet S.empty 0 0
        when (kept < count) (writeSlot t e countSlot kept)

-- | The same element again, without what is in it.
copyElement :: Tree s -> El -> ST s El
copyElement t e = do
    new <- newElement t noAtom
    for_ [nameSlot, attributesSlot, countSlot] \k -> readSlot t e k >>= writeSlot t new k
    kind <- readSlot t e kindSlot
    writeSlot t e kindSlot (sharing kind)
    writeSlot t new kindSlot (sharing kind)
    count <- readSlot t e countSlot
    willTake t (4 * count)
    pure new

-- | Add the attributes of a later tag for an element that it does not have. They come in at the end.
addLater :: Tree s -> [Attribute] -> El -> ST s ()
addLater t as e@(El i) = unless (null as) do
    known <- IM.lookup i <$> readMutVar (later t)
    l <- case known of
        Just l -> pure l
        Nothing -> Later [] . S.fromList . map attrName <$> attributesOf t e
    let addNew x a
            | attrName a `S.member` allNames x = x
            | otherwise = Later (a : laterAttributes x) (S.insert (attrName a) (allNames x))
        go x [] = x
        go x (b : bs) = let x' = addNew x b in x' `seq` go x' bs
        l' = go l as
    modifyMutVar' (later t) (IM.insert i l')

-- | Write the attributes of these elements again, with the later ones.
settle :: Tree s -> ST s ()
settle t =
    readMutVar (later t) >>= \ls -> for_ (IM.toList ls) \(i, l) -> do
        as <- attributesOf t (El i)
        start <- readPrimArray (bState (buffers t)) nodesUsedSlot
        let as' = as ++ reverse (laterAttributes l)
        for_ as' \(Attribute n v) -> writeAttribute t n v
        writeSlot t (El i) attributesSlot start
        writeSlot t (El i) countSlot (length as')

-- | The tag, the namespace, and whether another element has the same attributes.
kindOf :: Namespace -> Tag -> Int
kindOf ns tag = fromEnum tag + 256 * case ns of HTML -> 0; SVG -> 1; MathML -> 2
{-# INLINE kindOf #-}

sharing :: Int -> Int
sharing k = if isShared k then k else k + 1024

isShared :: Int -> Bool
isShared k = k >= 1024

elTag :: Tree s -> El -> ST s Tag
elTag t e = toEnum . (`rem` 256) <$> readSlot t e kindSlot
{-# INLINE elTag #-}

elNamespace :: Tree s -> El -> ST s Namespace
elNamespace t e = do
    k <- readSlot t e kindSlot
    pure case (k `quot` 256) `rem` 4 of
        0 -> HTML
        1 -> SVG
        _ -> MathML
{-# INLINE elNamespace #-}

elName :: Tree s -> El -> ST s Atom
elName t e = Atom <$> readSlot t e nameSlot

-- | Make it another element, before it is part of the tree.
setKind :: Tree s -> El -> Namespace -> Tag -> Atom -> ST s ()
setKind t e ns tag a = do
    writeSlot t e kindSlot (kindOf ns tag)
    writeSlot t e nameSlot (index a)

attributesOf :: Tree s -> El -> ST s [Attribute]
attributesOf t e = do
    start <- readSlot t e attributesSlot
    count <- readSlot t e countSlot
    arr <- readMutVar (bNodes (buffers t))
    let string j = do
            ref <- readRef arr j
            len <- readPrimArray arr (j + 1)
            stored (buffers t) ref len
        go k acc
            | k < 0 = pure acc
            | otherwise = do
                n <- string (start + 4 * k)
                v <- string (start + 4 * k + 2)
                go (k - 1) (Attribute n v : acc)
    go (count - 1) []

renameAttributes :: Tree s -> El -> (B.ByteString -> B.ByteString) -> ST s ()
renameAttributes t e f = do
    start <- readSlot t e attributesSlot
    as <- attributesOf t e
    for_ (zip [0 ..] as) \(k, Attribute n _) -> do
        let n' = f n
        when (n' /= n) do
            ref <- strRef (buffers t) n'
            arr <- readMutVar (bNodes (buffers t))
            writeRef arr (start + 4 * k) ref
            writePrimArray arr (start + 4 * k + 1) (B.length n')

position :: Tree s -> El -> ST s Int
position t e = readSlot t e positionSlot
{-# INLINE position #-}

setPosition :: Tree s -> El -> Int -> ST s ()
setPosition t e = writeSlot t e positionSlot
{-# INLINE setPosition #-}

-- | Or 'none'.
parentOf :: Tree s -> El -> ST s El
parentOf t e = El <$> readSlot t e parentSlot

--------------------------------------------------------------------------------
-- Changing the tree

-- | In an element: after all that is in it, or before one of its children.
data Place = Place !El !El

-- | Put a node that has no parent somewhere.
place :: Tree s -> Place -> El -> ST s ()
place t (Place p@(El pi') before@(El bi)) x@(El xi) = do
    writeSlot t x parentSlot pi'
    El prev <- El <$> if before == none then readSlot t p lastSlot else readSlot t before prevSlot
    writeSlot t x prevSlot prev
    writeSlot t x nextSlot bi
    if prev < 0 then writeSlot t p firstSlot xi else writeSlot t (El prev) nextSlot xi
    if before == none then writeSlot t p lastSlot xi else writeSlot t before prevSlot xi

-- | Take a node out of its parent.
detach :: Tree s -> El -> ST s ()
detach t x = do
    p <- parentOf t x
    unless (p == none) do
        prev <- readSlot t x prevSlot
        next <- readSlot t x nextSlot
        if prev < 0 then writeSlot t p firstSlot next else writeSlot t (El prev) nextSlot next
        if next < 0 then writeSlot t p lastSlot prev else writeSlot t (El next) prevSlot prev
        for_ [parentSlot, prevSlot, nextSlot] \k -> writeSlot t x k (-1)

-- | Move all that is in the first element to the second, which is empty.
moveKids :: Tree s -> El -> El -> ST s ()
moveKids t from to@(El toI) = do
    first <- readSlot t from firstSlot
    for_ [firstSlot, lastSlot] \k -> do
        readSlot t from k >>= writeSlot t to k
        writeSlot t from k (-1)
    let go i = unless (i < 0) do
            writeSlot t (El i) parentSlot toI
            go =<< readSlot t (El i) nextSlot
    go first

placeText :: Tree s -> Place -> B.ByteString -> ST s ()
placeText t p = placeString t p TagText

placeString :: Tree s -> Place -> Int -> B.ByteString -> ST s ()
placeString t p kind s = do
    ref <- strRef (buffers t) s
    (arr, i) <- reserve (buffers t) 6
    writePrimArray arr i kind
    writeRef arr (i + stringSlot) ref
    writePrimArray arr (i + stringSlot + 1) (B.length s)
    willTake t 3
    place t p (El i)

placeNote :: Tree s -> Place -> Misc -> ST s ()
placeNote t p = \case
    MiscComment s -> placeString t p TagComment s
    MiscInstruction (Instruction target s) -> do
        targetAt <- strRef (buffers t) target
        ref <- strRef (buffers t) s
        (arr, i) <- reserve (buffers t) 8
        writePrimArray arr i TagPI
        writeRef arr (i + stringSlot) targetAt
        writePrimArray arr (i + stringSlot + 1) (B.length target)
        writeRef arr (i + stringSlot + 2) ref
        writePrimArray arr (i + stringSlot + 3) (B.length s)
        willTake t 5
        place t p (El i)

--------------------------------------------------------------------------------
-- The result

-- | Texts next to each other, in order.
data TextRun = TextRun
    { pieces :: ![(StrRef, Int)]
    -- ^ as few as possible
    , beyond :: !Int
    -- ^ the sibling where it stops, or -1
    }

-- | The text in this node and in those right before it.
textRun :: MutablePrimArray s Int -> Int -> ST s TextRun
textRun arr i0 = do
    s0 <- string i0
    go [s0] =<< readPrimArray arr (i0 + prevSlot)
  where
    string i = (,) <$> readRef arr (i + stringSlot) <*> readPrimArray arr (i + stringSlot + 1)
    go !acc i
        | i < 0 = pure (TextRun acc i)
        | otherwise = do
            kind <- readPrimArray arr i
            if kind /= TagText then pure (TextRun acc i) else do
                s <- string i
                go (join s acc) =<< readPrimArray arr (i + prevSlot)
    join a@(ref, len) = \case
        (ref', len') : rest | follows ref len ref' -> let !both = len + len' in (ref, both) : rest
        acc -> a : acc

-- | Whether the second string starts where the first one, of this length, ends.
follows :: StrRef -> Int -> StrRef -> Bool
follows a len b
    | inSide a = inSide b && sidePosition a + len == sidePosition b
    | otherwise = not (inSide b) && inputOffsetOf a + len == inputOffsetOf b

{- | The element as it is now, and all that is in it, as a compact DOM. The
tree is of no use after this.
-}
compact :: Tree s -> El -> Prolog -> [Misc] -> ST s C.Document
compact t (El root) before after = do
    settle t
    arr <- readMutVar (bNodes (buffers t))
    size <- readPrimArray (compactSize t) 0
    when (size >= tooLarge) (throw HeapOverflow)
    out <- newPrimArray size
    names <- readMutVar (atomRefs t)
    let
        -- write the node at @i@ to @o@, and then all that follows
        node i o =
            readPrimArray arr i >>= \case
                TagElement -> do
                    a <- readPrimArray arr (i + nameSlot)
                    count <- readPrimArray arr (i + countSlot)
                    start <- readPrimArray arr (i + attributesSlot)
                    writePrimArray out o TagElement
                    copyMutablePrimArray out (o + 1) names (2 * a) 2
                    writePrimArray out (o + 3) count
                    unless (count == 0) (copyMutablePrimArray out (attrIndex o 0) arr start (4 * count))
                    let o' = attrIndex o count
                    first <- readPrimArray arr (i + firstSlot)
                    if first < 0
                        then writePrimArray out (o + 4) o' >> next i o'
                        else do
                            -- it is not on the stack any more: keep where it went
                            writePrimArray arr (i + positionSlot) o
                            node first o'
                TagPI -> do
                    writePrimArray out o TagPI
                    copyMutablePrimArray out (o + 1) arr (i + stringSlot) 4
                    next i (o + 5)
                TagText -> text i o
                kind -> do
                    writePrimArray out o kind
                    copyMutablePrimArray out (o + 1) arr (i + stringSlot) 2
                    next i (o + 3)
        next i o
            | i == root = pure o
            | otherwise = do
                sibling <- readPrimArray arr (i + nextSlot)
                if sibling >= 0
                    then node sibling o
                    else do
                        p <- readPrimArray arr (i + parentSlot)
                        at <- readPrimArray arr (p + positionSlot)
                        writePrimArray out (at + 4) o
                        next p o
        text i o = do
            writePrimArray out o TagText
            end <- lastText i
            if end == i
                then copyMutablePrimArray out (o + 1) arr (i + stringSlot) 2
                else do
                    run <- textRun arr end
                    (ref, len) <- joined (pieces run)
                    writeRef out (o + 1) ref
                    writePrimArray out (o + 2) len
            next end (o + 3)
        lastText i = do
            sibling <- readPrimArray arr (i + nextSlot)
            kind <- if sibling < 0 then pure (-1) else readPrimArray arr sibling
            if kind == TagText then lastText sibling else pure i
    end <- node root 0
    shrinkMutablePrimArray out end
    nodes <- unsafeFreezePrimArray out
    side <- frozenSide (buffers t)
    pure (Document (bInput (buffers t)) side nodes before after M.empty)
  where
    joined [x] = pure x
    joined xs = do
        let b = buffers t
            len = sum (map snd xs)
        used <- readPrimArray (bState b) sideUsedSlot
        side <- ensureSide b (used + len)
        let go _ [] = pure ()
            go at ((ref, n) : rest) = do
                if inSide ref
                    then copyMutableByteArray side at side (sidePosition ref) n
                    else copyIn side at (stringAt (bInput b) B.empty ref n)
                go (at + n) rest
        go used xs
        writePrimArray (bState b) sideUsedSlot (used + len)
        pure (sideRef used, len)

{- | The same as an ordinary DOM. It is made from the end, so that each list is
complete when it is put in its element.
-}
freeze :: Tree s -> El -> ST s Element
freeze t (El root) = do
    settle t
    side <- frozenSide b
    arr <- readMutVar (bNodes b)
    atoms <- readMutVar (atomRefs t)
    others <- M.size <$> readMutVar (otherAtoms t)
    names <- newSmallArray (knownAtoms + others) B.empty
    shared <- newMutVar IM.empty
    let string = stringAt (bInput b) side
        stringIn from i = string <$> readRef from i <*> readPrimArray from (i + 1)
    for_ [0 .. knownAtoms + others - 1] \a -> do
        len <- readPrimArray atoms (2 * a + 1)
        unless (len < 0) (writeSmallArray names a =<< stringIn atoms (2 * a))
    let element i = do
            name <- readSmallArray names =<< readPrimArray arr (i + nameSlot)
            kind <- readPrimArray arr (i + kindSlot)
            start <- readPrimArray arr (i + attributesSlot)
            count <- readPrimArray arr (i + countSlot)
            as <- if isShared kind && count > 0 then sharedAttributes start count else attributes start (count - 1) []
            Element name as <$> (kids [] =<< readPrimArray arr (i + lastSlot))
        attributes start k acc
            | k < 0 = pure acc
            | otherwise = do
                n <- stringIn arr (start + 4 * k)
                v <- stringIn arr (start + 4 * k + 2)
                attributes start (k - 1) (Attribute n v : acc)
        sharedAttributes start count =
            IM.lookup start <$> readMutVar shared >>= \case
                Just as -> pure as
                Nothing -> do
                    as <- attributes start (count - 1) []
                    modifyMutVar' shared (IM.insert start as)
                    pure as
        kids acc i
            | i < 0 = pure acc
            | otherwise =
                readPrimArray arr i >>= \case
                    TagElement -> do
                        !e <- element i
                        before (DOM.NodeElement e) i
                    TagText -> do
                        run <- textRun arr i
                        let !x = case pieces run of
                                [(ref, len)] -> string ref len
                                xs -> B.concat (map (uncurry string) xs)
                        kids (DOM.NodeText x : acc) (beyond run)
                    TagComment -> do
                        !x <- stringIn arr (i + stringSlot)
                        before (DOM.NodeComment x) i
                    _ -> do
                        !x <- Instruction <$> stringIn arr (i + stringSlot) <*> stringIn arr (i + stringSlot + 2)
                        before (DOM.NodeInstruction x) i
          where
            before x i' = kids (x : acc) =<< readPrimArray arr (i' + prevSlot)
    element root
  where
    b = buffers t
