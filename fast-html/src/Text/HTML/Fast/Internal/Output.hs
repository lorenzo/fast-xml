{-# LANGUAGE PatternSynonyms #-}

-- | What the finished tree becomes: a compact DOM or an ordinary one.
module Text.HTML.Fast.Internal.Output (
    Output (..),
    compactOutput,
    offsetsOutput,
    Offsets (..),
    ordinaryOutput,
) where

import Control.Exception (AsyncException (HeapOverflow), throw)
import Control.Monad (unless, when)
import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as M
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray

import Text.HTML.Fast.Internal.Tag (Atom (..), knownAtoms)
import Text.HTML.Fast.Internal.Tree
import Text.XML.Fast.Internal.Compact hiding (Document, Node)
import Text.XML.Fast.Internal.Compact qualified as Compact
import Text.XML.Fast.Types

{- | Makes the result from the root element, and from what is before and after
it. The tree is of no use after that.
-}
newtype Output a = Output (forall s. Tree s -> El -> Prolog -> [Misc] -> ST s a)

compactOutput :: Output Compact.Document
compactOutput = Output \t root before after -> fst <$> compact False t root before after

-- | With where the tags of the elements are.
offsetsOutput :: Output (Compact.Document, Offsets)
offsetsOutput = Output (compact True)

ordinaryOutput :: Output Document
ordinaryOutput = Output \t root before after -> (\e -> Document before e after) <$> ordinary t root

--------------------------------------------------------------------------------
-- Text

-- | Texts next to each other, in order.
data TextRun = TextRun
    { pieces :: ![Str]
    -- ^ as few as possible
    , beyond :: !Int
    -- ^ the sibling where it stops, or -1
    }

-- | The text in this node and in those right before it.
textRun :: MutablePrimArray s Int -> Int -> ST s TextRun
textRun arr = go []
  where
    go !acc i = do
        kind <- if i < 0 then pure (-1) else readPrimArray arr i
        if kind /= TagText
            then pure (TextRun acc i)
            else do
                s <- readStr arr (i + stringSlot)
                go (join s acc) =<< readPrimArray arr (i + prevSlot)
    join s@(Str ref len) = \case
        s'@(Str _ len') : rest | s `endsAt` s' -> let !both = len + len' in Str ref both : rest
        acc -> s : acc

-- | Whether the second string starts where the first one ends.
endsAt :: Str -> Str -> Bool
endsAt (Str a len) (Str b _)
    | inSide a = inSide b && sidePosition a + len == sidePosition b
    | otherwise = not (inSide b) && inputOffsetOf a + len == inputOffsetOf b

--------------------------------------------------------------------------------
-- The compact DOM

{- | Where the start tags are, or -1 for elements without one. That of the
element at index @i@ of the compact DOM is at @i / 5@: no two elements have the
same, as each takes 5 numbers or more.
-}
newtype Offsets = Offsets (PrimArray Int)

-- | Given whether to make the offsets.
compact :: Bool -> Tree s -> El -> Prolog -> [Misc] -> ST s (Compact.Document, Offsets)
compact withOffsets t (El root) before after = do
    settle t
    arr <- readMutVar (bNodes b)
    size <- readPrimArray (compactSize t) 0
    when (size >= tooLarge) (throw HeapOverflow)
    out <- newPrimArray size
    offsets <- newPrimArray (if withOffsets then size `quot` 5 + 1 else 0)
    nameOf <- namesOnce t
    let
        -- write the node at @i@ to @o@, and then all that follows
        node i o =
            readPrimArray arr i >>= \kind -> if isElement kind then element kind i o else do
                writePrimArray out o kind
                case kind of
                    TagText -> do
                        end <- lastText i
                        s <- if end == i then readStr arr (i + stringSlot) else joined t . pieces =<< textRun arr end
                        writeStr out (o + 1) s
                        next end (o + 3)
                    TagPI -> do
                        copyMutablePrimArray out (o + 1) arr (i + stringSlot) 4
                        next i (o + 5)
                    _ -> do
                        copyMutablePrimArray out (o + 1) arr (i + stringSlot) 2
                        next i (o + 3)
        element kind i o = do
            writePrimArray out o TagElement
            when withOffsets (writePrimArray offsets (o `quot` 5) (startOf kind))
            count <- readPrimArray arr (i + countSlot)
            start <- readPrimArray arr (i + attributesSlot)
            first <- readPrimArray arr (i + firstSlot)
            writeStr out (o + 1) =<< nameOf . Atom =<< readPrimArray arr (i + nameSlot)
            writePrimArray out (o + 3) count
            unless (count == 0) (copyMutablePrimArray out (attrIndex o 0) arr start (4 * count))
            let inside = attrIndex o count
            if first < 0
                then close o inside >> next i inside
                else do
                    -- it is not on the stack any more: keep where it went
                    writePrimArray arr (i + positionSlot) o
                    node first inside
        -- the element at @o@ goes up to here
        close o = writePrimArray out (o + 4)
        next i o
            | i == root = pure o
            | otherwise = do
                sibling <- readPrimArray arr (i + nextSlot)
                if sibling >= 0
                    then node sibling o
                    else do
                        parent <- readPrimArray arr (i + parentSlot)
                        (`close` o) =<< readPrimArray arr (parent + positionSlot)
                        next parent o
        lastText i = do
            sibling <- readPrimArray arr (i + nextSlot)
            kind <- if sibling < 0 then pure (-1) else readPrimArray arr sibling
            if kind == TagText then lastText sibling else pure i
    used <- node root 0
    shrinkMutablePrimArray out used
    nodes <- unsafeFreezePrimArray out
    side <- frozenSide b
    when withOffsets (shrinkMutablePrimArray offsets (used `quot` 5 + 1))
    starts <- unsafeFreezePrimArray offsets
    pure (Compact.Document (bInput b) side nodes before after M.empty, Offsets starts)
  where
    b = buffers t

-- | Gives the names of elements, each of which it stores when it first comes up.
namesOnce :: Tree s -> ST s (Atom -> ST s Str)
namesOnce t = do
    others <- readMutVar (otherNames t)
    let size = 2 * (knownAtoms + IM.size (namesByAtom others))
    strings <- newPrimArray size
    setPrimArray strings 0 size (-1)
    pure \(Atom a) -> do
        s@(Str _ len) <- readStr strings (2 * a)
        if len >= 0
            then pure s
            else do
                new <- storeStr t (nameOf others (Atom a))
                writeStr strings (2 * a) new
                pure new
{-# INLINE namesOnce #-}

-- | These strings as one.
joined :: Tree s -> [Str] -> ST s Str
joined _ [s] = pure s
joined t ss = do
    used <- readPrimArray (bState b) sideUsedSlot
    let len = sum [n | Str _ n <- ss]
    side <- ensureSide b (used + len)
    let go _ [] = pure ()
        go at (Str ref n : rest) = do
            if inSide ref
                then copyMutableByteArray side at side (sidePosition ref) n
                else copyIn side at (stringAt (bInput b) B.empty ref n)
            go (at + n) rest
    go used ss
    writePrimArray (bState b) sideUsedSlot (used + len)
    pure (Str (sideRef used) len)
  where
    b = buffers t

--------------------------------------------------------------------------------
-- The ordinary DOM

-- | It is made from the end, so that each list is complete when it is put in its element.
ordinary :: Tree s -> El -> ST s Element
ordinary t (El root) = do
    settle t
    side <- frozenSide (buffers t)
    arr <- readMutVar (bNodes (buffers t))
    others <- readMutVar (otherNames t)
    shared <- newMutVar IM.empty
    let string (Str ref len) = stringAt (bInput (buffers t)) side ref len
        stringIn i = do
            s <- readStr arr i
            pure $! string s
        element i = do
            !name <- nameOf others . Atom <$> readPrimArray arr (i + nameSlot)
            start <- readPrimArray arr (i + attributesSlot)
            count <- readPrimArray arr (i + countSlot)
            as <- if count == 0 || start == i + elementSize then attributes start count else sharedAttributes start count
            Element name as <$> (children [] =<< readPrimArray arr (i + lastSlot))
        attributes start count = go [] (start + 4 * (count - 1))
          where
            go acc j
                | j < start = pure acc
                | otherwise = do
                    !a <- Attribute <$> stringIn j <*> stringIn (j + 2)
                    go (a : acc) (j - 4)
        -- all copies of an element get the same list
        sharedAttributes start count =
            IM.lookup start <$> readMutVar shared >>= \case
                Just as -> pure as
                Nothing -> do
                    as <- attributes start count
                    modifyMutVar' shared (IM.insert start as)
                    pure as
        -- this child and those before it
        children acc i
            | i < 0 = pure acc
            | otherwise =
                readPrimArray arr i >>= \case
                    kind | isElement kind -> add . NodeElement =<< element i
                    TagText -> do
                        run <- textRun arr i
                        let !x = case pieces run of
                                [s] -> string s
                                ss -> B.concat (map string ss)
                        children (NodeText x : acc) (beyond run)
                    TagComment -> add . NodeComment =<< stringIn (i + stringSlot)
                    _ -> do
                        target <- stringIn (i + stringSlot)
                        add . NodeInstruction . Instruction target =<< stringIn (i + stringSlot + 2)
          where
            add !x = children (x : acc) =<< readPrimArray arr (i + prevSlot)
    element root
