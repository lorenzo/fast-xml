{- | The stack of open elements. It remembers where the last element with each
name is, which answers the questions about what is "in scope" without a walk
down the stack.
-}
module Text.HTML.Fast.Internal.Stack (
    Stack,
    newStack,
    Open (..),
    htmlKey,
    Key,
    foreignKey,
    push,
    pop,
    unwind,
    remove,
    height,
    openAt,
    openFrom,

    -- * Where the last element is
    lastOpen,
    lastOpenOf,
    Bound (..),
    bound,
    special,
) where

import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Foldable (for_)
import Data.Primitive.MutVar
import Data.Primitive.PrimArray

import Text.HTML.Fast.Foreign (Namespace (..))
import Text.HTML.Fast.Internal.Tag
import Text.HTML.Fast.Internal.Tree

data Stack s = Stack
    { entries :: !(MutVar s (MutablePrimArray s Int))
    , lastOnes :: !(MutVar s (MutablePrimArray s Int))
    -- ^ by 'Key': the position of the last element with it, or -1
    , count :: !(MutablePrimArray s Int)
    -- ^ one number
    }

{- | The name of an element, to find it by. Elements of SVG and MathML are apart
from those of HTML, and have their name in lower case here.
-}
newtype Key = Key Int

htmlKey, foreignKey :: Atom -> Key
htmlKey (Atom a) = Key (2 * a)
foreignKey (Atom a) = Key (2 * a + 1)

data Open = Open {openEl :: !El, openKey :: !Key}

-- Each entry has these:
--
--   0  the element
--   1  its key
--   2  the position of the last element under it with the same key, or -1
--   3- the position of the last element that each 'Bound' is about, itself included

elementSlot, keySlot, hiddenSlot, entrySize :: Int
elementSlot = 0
keySlot = 1
hiddenSlot = 2
entrySize = 8

boundSlot :: Bound -> Int
boundSlot b = 3 + fromEnum b

-- | Elements that a search stops at.
data Bound
    = -- | that nothing outside of is in scope
      Scope
    | -- | that an end tag for something outside of them does not close
      Special
    | -- | that a new list item does not close an item outside of
      Item
    | -- | of HTML at all
      AnyHtml
    deriving (Enum)

newStack :: ST s (Stack s)
newStack = do
    es <- newPrimArray (32 * entrySize)
    ls <- newPrimArray (2 * knownAtoms)
    setPrimArray ls 0 (2 * knownAtoms) (-1)
    n <- newPrimArray 1
    writePrimArray n 0 0
    Stack <$> newMutVar es <*> newMutVar ls <*> pure n

-- | How many elements are open. The root is at 0.
height :: Stack s -> ST s Int
height st = readPrimArray (count st) 0
{-# INLINE height #-}

push :: Tree s -> Stack s -> Open -> ST s ()
push t st (Open e@(El i) (Key key)) = do
    n <- height st
    es <- room (entries st) ((n + 1) * entrySize) 0
    ls <- room (lastOnes st) (key + 1) (-1)
    tag <- elTag t e
    ns <- elNamespace t e
    let at = n * entrySize
        below b = if n == 0 then pure (-1) else readPrimArray es (at - entrySize + boundSlot b)
        setBound b here = writePrimArray es (at + boundSlot b) =<< if here then pure n else below b
    writePrimArray es (at + elementSlot) i
    writePrimArray es (at + keySlot) key
    writePrimArray es (at + hiddenSlot) =<< readPrimArray ls key
    setBound Scope (tag `member` scopeBounds)
    setBound Special (tag `member` special)
    setBound Item (tag `member` itemBounds)
    setBound AnyHtml (ns == HTML)
    writePrimArray ls key n
    writePrimArray (count st) 0 (n + 1)
    setPosition t e n

-- | The array, made larger if it is too small for this size.
room :: MutVar s (MutablePrimArray s Int) -> Int -> Int -> ST s (MutablePrimArray s Int)
room var need fill = do
    arr <- readMutVar var
    size <- getSizeofMutablePrimArray arr
    if need <= size
        then pure arr
        else do
            let size' = max need (2 * size)
            bigger <- resizeMutablePrimArray arr size'
            setPrimArray bigger size (size' - size) fill
            writeMutVar var bigger
            pure bigger
{-# INLINE room #-}

-- | Take off the last element.
pop :: Tree s -> Stack s -> ST s ()
pop t st = do
    n <- subtract 1 <$> height st
    es <- readMutVar (entries st)
    ls <- readMutVar (lastOnes st)
    let at = n * entrySize
    key <- readPrimArray es (at + keySlot)
    writePrimArray ls key =<< readPrimArray es (at + hiddenSlot)
    i <- readPrimArray es (at + elementSlot)
    setPosition t (El i) (-1)
    writePrimArray (count st) 0 n

-- | Take off all elements from this position on.
unwind :: Tree s -> Stack s -> Int -> ST s ()
unwind t st n = do
    h <- height st
    when (h > n) (pop t st >> unwind t st n)

-- | Take this element out, which is open.
remove :: Tree s -> Stack s -> El -> ST s ()
remove t st e = do
    n <- position t e
    above <- openFrom st (n + 1)
    unwind t st n
    for_ above (push t st)

openAt :: Stack s -> Int -> ST s Open
openAt st n = do
    es <- readMutVar (entries st)
    let at = n * entrySize
    Open . El <$> readPrimArray es (at + elementSlot) <*> (Key <$> readPrimArray es (at + keySlot))
{-# INLINE openAt #-}

-- | From this position on, up to the current element.
openFrom :: Stack s -> Int -> ST s [Open]
openFrom st from = go [] . subtract 1 =<< height st
  where
    go acc n
        | n < from = pure acc
        | otherwise = openAt st n >>= \o -> go (o : acc) (n - 1)

-- | The position of the last element with this key, or -1.
lastOpen :: Stack s -> Key -> ST s Int
lastOpen st (Key key) = do
    ls <- readMutVar (lastOnes st)
    size <- getSizeofMutablePrimArray ls
    if key < 0 || key >= size then pure (-1) else readPrimArray ls key
{-# INLINE lastOpen #-}

-- | The position of the last element with one of these tags of HTML, or -1.
lastOpenOf :: Stack s -> [Tag] -> ST s Int
-- As a fold, so that it becomes a few reads where the list is written out.
lastOpenOf st ts = do
    ls <- readMutVar (lastOnes st)
    let step t next !acc = do
            n <- readPrimArray ls (fromEnum t * 2)
            next (if n > acc then n else acc)
    foldr step pure ts (-1)
{-# INLINE lastOpenOf #-}

-- | The position of the last element that a search stops at, or -1.
bound :: Stack s -> Bound -> ST s Int
bound st b = do
    n <- height st
    es <- readMutVar (entries st)
    readPrimArray es ((n - 1) * entrySize + boundSlot b)
{-# INLINE bound #-}

scopeBounds :: TagSet
scopeBounds =
    tags [Applet, Caption, Html, Table, Td, Th, Marquee, Object, Select, Template, HtmlPoint, MathTextPoint, AnnotationXml]

special :: TagSet
special = tags (Address : Div : P : otherSpecial)

itemBounds :: TagSet
itemBounds = tags otherSpecial

otherSpecial :: [Tag]
otherSpecial =
    [ Applet, Area, Article, Aside, Base, Basefont, Bgsound, Blockquote, Body, Br, Button, Caption, Center
    , Col, Colgroup, Dd, Details, Dir, Dl, Dt, Embed, Fieldset, Figcaption, Figure, Footer, Form, Frame
    , Frameset, H1, H2, H3, H4, H5, H6, Head, Header, Hgroup, Hr, Html, Iframe, Img, Input, Keygen, Li, Link
    , Listing, Main, Marquee, Menu, Meta, Nav, Noembed, Noframes, Noscript, Object, Ol, Param, Plaintext, Pre
    , Script, Search, Section, Select, Source, Style, Summary, Table, Tbody, Td, Template, Textarea, Tfoot, Th
    , Thead, Title, Tr, Track, Ul, Wbr, Xmp
    , MathTextPoint, HtmlPoint, AnnotationXml, Stray
    ]
