{-# LANGUAGE PatternSynonyms #-}

{- | The tree while it is being built, in the manner of the compact DOM of
@fast-xml@: one array of numbers, in the order in which the nodes are made,
with strings as references to the input. HTML has rules that move nodes that
are in the tree already, so unlike there, nodes have links to those around
them. "Text.HTML.Fast.Internal.Output" puts them in the order of the document.
-}
module Text.HTML.Fast.Internal.Tree (
    Tree (..),
    Names (..),
    newTree,

    -- * Names
    atomFor,
    existingAtom,
    atomName,
    nameOf,

    -- * Elements
    El (..),
    none,
    newElement,
    newElementFor,
    addAttribute,
    dropRepeats,
    copyElement,
    countOf,
    startsWith,
    addLater,
    settle,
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
    unwrap,
    moveKids,

    -- * Records, for "Text.HTML.Fast.Internal.Output"
    isElement,
    startOf,
    parentSlot,
    prevSlot,
    nextSlot,
    stringSlot,
    nameSlot,
    firstSlot,
    lastSlot,
    positionSlot,
    attributesSlot,
    countSlot,
    elementSize,
    tooLarge,

    -- * Strings in them
    Str (..),
    readStr,
    writeStr,
    storeStr,
) where

import Control.Monad (unless, when)
import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.Foldable (for_)
import Data.IntMap.Strict qualified as IM
import Data.List qualified as L
import Data.Map.Strict qualified as M
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Set qualified as S
import Data.Traversable (for)
import Foreign.Storable (sizeOf)

import Text.HTML.Fast.Foreign (Namespace (..))
import Text.HTML.Fast.Internal.Lexer (Raw (..), rawName)
import Text.HTML.Fast.Internal.Tag
import Text.XML.Fast.Internal.Compact
import Text.XML.Fast.Types (Attribute (..), Instruction (..), Misc (..))

data Tree s = Tree
    { buffers :: !(Builder s)
    , otherNames :: !(MutVar s Names)
    , compactSize :: !(MutablePrimArray s Int)
    -- ^ one number: how long the array of the compact DOM gets at most
    , later :: !(MutVar s (IM.IntMap Later))
    -- ^ by element
    }

-- | The names that only this page has, with numbers from 'knownAtoms' on.
data Names = Names
    { atomsByName :: !(M.Map B.ByteString Atom)
    , namesByAtom :: !(IM.IntMap B.ByteString)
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
    size <- newPrimArray 1
    writePrimArray size 0 0
    Tree <$> newBuilder s <*> newMutVar (Names M.empty IM.empty) <*> pure size <*> newMutVar IM.empty

--------------------------------------------------------------------------------
-- Records
--
-- Each starts with these:
--
--   0  the kind, as in the compact DOM, but for elements see 'startOf'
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
-- can move away later anyhow. That happens in the output.

parentSlot, prevSlot, nextSlot, stringSlot :: Int
parentSlot = 1
prevSlot = 2
nextSlot = 3
stringSlot = 4

nameSlot, kindSlot, firstSlot, lastSlot, positionSlot, attributesSlot, countSlot, elementSize :: Int
nameSlot = 4
-- | The tag and the namespace, see 'kindOf'.
kindSlot = 5
-- | The first and the last child.
firstSlot = 6
lastSlot = 7
-- | Where it is on the stack of open elements, or -1.
positionSlot = 8
{- | Where its attributes are, a name and a value each, as in the compact DOM:
right after it, unless it is a copy of another element, or got more later.
-}
attributesSlot = 9
countSlot = 10
elementSize = 11

{- | Whether a record that starts with this number is an element. Those start
with 0, or with a negative number for where their tag is in the input, which
so takes no room, and no time to speak of.
-}
isElement :: Int -> Bool
isElement = (<= TagElement)

-- | Where its tag is, or -1 if it has none, given the number that an element starts with.
startOf :: Int -> Int
startOf kind = negate kind - 1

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

{- | Room for a record of this size, which takes the second size in the compact
DOM. It gives the array and the index: arrays from before are out of date.
-}
newRecord :: Tree s -> Int -> Int -> ST s (MutablePrimArray s Int, Int)
newRecord t size sizeThere = willTake t sizeThere >> reserve (buffers t) size
{-# INLINE newRecord #-}

willTake :: Tree s -> Int -> ST s ()
willTake t k = readPrimArray (compactSize t) 0 >>= writePrimArray (compactSize t) 0 . min tooLarge . (+ k)
{-# INLINE willTake #-}

-- | More than an array can have: its size in bytes has to be an 'Int' too.
tooLarge :: Int
tooLarge = maxBound `quot` sizeOf (0 :: Int)

-- | Where a string is, and its length: two numbers in a record.
data Str = Str !StrRef !Int

readStr :: MutablePrimArray s Int -> Int -> ST s Str
readStr arr i = do
    ref <- readRef arr i
    len <- readPrimArray arr (i + 1)
    pure (Str ref len)
{-# INLINE readStr #-}

writeStr :: MutablePrimArray s Int -> Int -> Str -> ST s ()
writeStr arr i (Str ref len) = writeRef arr i ref >> writePrimArray arr (i + 1) len
{-# INLINE writeStr #-}

storeStr :: Tree s -> B.ByteString -> ST s Str
storeStr t s = do
    ref <- strRef (buffers t) s
    pure (Str ref (B.length s))
{-# INLINE storeStr #-}

loadStr :: Tree s -> MutablePrimArray s Int -> Int -> ST s B.ByteString
loadStr t arr i = readStr arr i >>= \(Str ref len) -> stored (buffers t) ref len
{-# INLINE loadStr #-}

--------------------------------------------------------------------------------
-- Names

-- | The number of a name, which gets one if it has none.
atomFor :: Tree s -> Raw -> ST s Atom
atomFor t raw = do
    known <- existingAtom t raw
    if known /= noAtom then pure known else do
        Names atoms names <- readMutVar (otherNames t)
        let a = knownAtoms + M.size atoms
            name = rawName raw
        writeMutVar (otherNames t) (Names (M.insert name (Atom a) atoms) (IM.insert a name names))
        pure (Atom a)

-- | The number of a name, or 'noAtom' if no element has it so far.
existingAtom :: Tree s -> Raw -> ST s Atom
existingAtom t raw
    | a /= noAtom = pure a
    | otherwise = M.findWithDefault noAtom name . atomsByName <$> readMutVar (otherNames t)
  where
    !name = rawName raw
    a = knownAtom name

-- | The name of an element that there is.
atomName :: Tree s -> Atom -> ST s B.ByteString
atomName t a = (`nameOf` a) <$> readMutVar (otherNames t)

nameOf :: Names -> Atom -> B.ByteString
nameOf others (Atom a)
    | a < knownAtoms = knownName (Atom a)
    | otherwise = namesByAtom others IM.! a

--------------------------------------------------------------------------------
-- Elements

-- | An HTML element without attributes, which is nowhere so far.
newElement :: Tree s -> Atom -> ST s El
newElement t = newElementAt t (-1)

-- | One with this name, which is in its tag.
newElementFor :: Tree s -> Raw -> ST s El
newElementFor t n@(Raw _ name) = newElementAt t (inputOffset (buffers t) name - 1) =<< atomFor t n
{-# INLINE newElementFor #-}

newElementAt :: Tree s -> Int -> Atom -> ST s El
newElementAt t !start a@(Atom name) = do
    (arr, i) <- newRecord t elementSize 5
    writePrimArray arr i (negate start - 1)
    for_ [parentSlot, prevSlot, nextSlot, firstSlot, lastSlot, positionSlot] \k -> writePrimArray arr (i + k) (-1)
    writePrimArray arr (i + nameSlot) name
    writePrimArray arr (i + kindSlot) (kindOf HTML (tagOf a))
    writePrimArray arr (i + attributesSlot) (i + elementSize)
    writePrimArray arr (i + countSlot) 0
    pure (El i)

-- | If the first has no tag so far, it is that of the second.
startsWith :: Tree s -> El -> El -> ST s ()
startsWith t e from = do
    kind <- readSlot t e 0
    when (startOf kind < 0) (writeSlot t e 0 =<< readSlot t from 0)

-- | Add one to the element that was made last.
addAttribute :: Tree s -> El -> B.ByteString -> B.ByteString -> ST s ()
addAttribute t e n v = do
    writeAttribute t n v
    writeSlot t e countSlot . (+ 1) =<< readSlot t e countSlot
{-# INLINE addAttribute #-}

writeAttribute :: Tree s -> B.ByteString -> B.ByteString -> ST s ()
writeAttribute t !n !v = do
    name <- storeStr t n
    value <- storeStr t v
    (arr, j) <- newRecord t 4 4
    writeStr arr j name
    writeStr arr (j + 2) value
{-# INLINE writeAttribute #-}

-- | Of attributes with the same name, keep only the first.
dropRepeats :: Tree s -> El -> ST s ()
dropRepeats t e = do
    count <- readSlot t e countSlot
    when (count > 1) do
        arr <- readMutVar (bNodes (buffers t))
        start <- readSlot t e attributesSlot
        let at k = start + 4 * k
            same j k = do
                Str a len <- readStr arr (at j)
                Str b len' <- readStr arr (at k)
                if len == len' then sameBytes (buffers t) a b len else pure False
            -- the first @kept@ are all different, and @seen@ has their names if there are many
            go seen kept k
                | k >= count = pure kept
                | count <= 12 = anyM (`same` k) [0 .. kept - 1] >>= keepUnless seen kept k
                | otherwise = do
                    n <- loadStr t arr (at k)
                    keepUnless (S.insert n seen) kept k (n `S.member` seen)
            keepUnless seen kept k repeated
                | repeated = go seen kept (k + 1)
                | otherwise = do
                    when (kept < k) (copyMutablePrimArray arr (at kept) arr (at k) 4)
                    go seen (kept + 1) (k + 1)
        writeSlot t e countSlot =<< go S.empty 0 0
  where
    anyM p = foldr (\x rest -> p x >>= \yes -> if yes then pure True else rest) (pure False)

-- | The same element again, without what is in it. It shares the attributes.
copyElement :: Tree s -> El -> ST s El
copyElement t e = do
    new <- newElement t noAtom
    for_ [0, nameSlot, kindSlot, attributesSlot, countSlot] \k -> readSlot t e k >>= writeSlot t new k
    count <- readSlot t e countSlot
    willTake t (4 * count)
    pure new

-- | The number of its attributes.
countOf :: Tree s -> El -> ST s Int
countOf t e = readSlot t e countSlot

-- | Add the attributes of a later tag for an element that it does not have. They come in at the end.
addLater :: Tree s -> [Attribute] -> El -> ST s ()
addLater t as e@(El i) = unless (null as) do
    known <- IM.lookup i <$> readMutVar (later t)
    l <- case known of
        Just l -> pure l
        Nothing -> Later [] . S.fromList . map attrName <$> attributesOf t e
    modifyMutVar' (later t) (IM.insert i (L.foldl' addNew l as))
  where
    addNew l a
        | attrName a `S.member` allNames l = l
        | otherwise = Later (a : laterAttributes l) (S.insert (attrName a) (allNames l))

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

-- | Both in one number, which keeps the records small.
kindOf :: Namespace -> Tag -> Int
kindOf ns tag = 256 * fromEnum ns + fromEnum tag

elTag :: Tree s -> El -> ST s Tag
elTag t e = toEnum . (`rem` 256) <$> readSlot t e kindSlot
{-# INLINE elTag #-}

elNamespace :: Tree s -> El -> ST s Namespace
elNamespace t e = toEnum . (`quot` 256) <$> readSlot t e kindSlot
{-# INLINE elNamespace #-}

elName :: Tree s -> El -> ST s Atom
elName t e = Atom <$> readSlot t e nameSlot

-- | Make it another element, before it is part of the tree.
setKind :: Tree s -> El -> Namespace -> Tag -> Atom -> ST s ()
setKind t e ns tag (Atom name) = do
    writeSlot t e kindSlot (kindOf ns tag)
    writeSlot t e nameSlot name

attributesOf :: Tree s -> El -> ST s [Attribute]
attributesOf t e = do
    start <- readSlot t e attributesSlot
    count <- readSlot t e countSlot
    arr <- readMutVar (bNodes (buffers t))
    for [start, start + 4 .. start + 4 * (count - 1)] \j -> Attribute <$> loadStr t arr j <*> loadStr t arr (j + 2)

renameAttributes :: Tree s -> El -> (B.ByteString -> B.ByteString) -> ST s ()
renameAttributes t e f = do
    start <- readSlot t e attributesSlot
    as <- attributesOf t e
    for_ (zip [start, start + 4 ..] as) \(j, Attribute n _) -> do
        let n' = f n
        when (n' /= n) do
            name <- storeStr t n'
            arr <- readMutVar (bNodes (buffers t))
            writeStr arr j name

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
place t (Place (El p) (El before)) (El x) = do
    -- the array stays the same here, so get it only once
    arr <- readMutVar (bNodes (buffers t))
    let link i slot = writePrimArray arr (i + slot)
        atEnd = before < 0
    prev <- if atEnd then readPrimArray arr (p + lastSlot) else readPrimArray arr (before + prevSlot)
    link x parentSlot p
    link x prevSlot prev
    link x nextSlot before
    if prev < 0 then link p firstSlot x else link prev nextSlot x
    if atEnd then link p lastSlot x else link before prevSlot x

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

-- | Put what is in an element in its place, if it is in the tree.
unwrap :: Tree s -> El -> ST s ()
unwrap t e = do
    p <- parentOf t e
    unless (p == none) do
        before <- El <$> readSlot t e nextSlot
        kids <- El <$> readSlot t e firstSlot
        detach t e
        let go kid = unless (kid == none) do
                next <- El <$> readSlot t kid nextSlot
                place t (Place p before) kid
                go next
        go kids

placeText :: Tree s -> Place -> B.ByteString -> ST s ()
placeText t p = placeString t p TagText

placeString :: Tree s -> Place -> Int -> B.ByteString -> ST s ()
placeString t p kind s = do
    string <- storeStr t s
    (arr, i) <- newRecord t 6 3
    writePrimArray arr i kind
    writeStr arr (i + stringSlot) string
    place t p (El i)

placeNote :: Tree s -> Place -> Misc -> ST s ()
placeNote t p = \case
    MiscComment s -> placeString t p TagComment s
    MiscInstruction (Instruction target s) -> do
        target' <- storeStr t target
        string <- storeStr t s
        (arr, i) <- newRecord t 8 5
        writePrimArray arr i TagPI
        writeStr arr (i + stringSlot) target'
        writeStr arr (i + stringSlot + 2) string
        place t p (El i)
