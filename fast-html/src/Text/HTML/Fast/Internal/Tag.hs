-- | The elements that HTML has rules for, and names, as something quicker to compare than strings.
module Text.HTML.Fast.Internal.Tag (
    Tag (..),
    tagName,

    -- * Names
    Atom (..),
    noAtom,
    atomOf,
    tagOf,
    knownAtom,
    knownAtoms,
    knownName,

    -- * Sets
    TagSet,
    tags,
    member,
    without,
) where

import Data.Bits
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe qualified as BU
import Data.Char (toLower)
import Data.Foldable (for_)
import Data.Primitive.PrimArray
import Data.Primitive.SmallArray
import Data.Word (Word64)

{- | What an element is to the tree builder: an HTML element with this name, or
one of the last six.
-}
data Tag
    = A | Address | Applet | Area | Article | Aside | B | Base | Basefont | Bgsound | Big
    | Blockquote | Body | Br | Button | Caption | Center | Code | Col | Colgroup | Dd
    | Details | Dialog | Dir | Div | Dl | Dt | Em | Embed | Fieldset | Figcaption | Figure
    | Font | Footer | Form | Frame | Frameset | H1 | H2 | H3 | H4 | H5 | H6 | Head | Header
    | Hgroup | Hr | Html | I | Iframe | Image | Img | Input | Keygen | Li | Link | Listing
    | Main | Marquee | Math | Menu | Meta | Nav | Nobr | Noembed | Noframes | Noscript
    | Object | Ol | Optgroup | Option | P | Param | Plaintext | Pre | Rb | Rp | Rt | Rtc
    | Ruby | S | Script | Search | Section | Select | Small | Source | Span | Strike | Strong
    | Style | Sub | Summary | Sup | Svg | Table | Tbody | Td | Template | Textarea | Tfoot | Th | Thead
    | Title | Tr | Track | Tt | U | Ul | Var | Wbr | Xmp
    | -- | an HTML element with any other name
      Ordinary
    | -- | an element of SVG or MathML with HTML in it: an HTML integration point
      HtmlPoint
    | -- | an element of MathML with HTML in it: a MathML text integration point
      MathTextPoint
    | -- | @annotation-xml@ that is not an 'HtmlPoint'
      AnnotationXml
    | -- | any other element of SVG or MathML
      Foreign
    | -- | a part of a table that is not in one, see 'optStrayCells'
      Stray
    deriving (Eq, Ord, Enum, Bounded, Show)

{- | The name of an element as a number. Those of a 'Tag' have its number, and
other common names come next: the same for all pages. The tree builder gives
any other name that it comes across a number from 'knownAtoms' on.
-}
newtype Atom = Atom Int
    deriving (Eq)

-- | Of a name that there is no number for.
noAtom :: Atom
noAtom = Atom (-1)

atomOf :: Tag -> Atom
atomOf t = Atom (fromEnum t)

-- | What an HTML element with this name is.
tagOf :: Atom -> Tag
tagOf (Atom a)
    | a >= 0 && a < fromEnum Ordinary = toEnum a
    | otherwise = Ordinary
{-# INLINE tagOf #-}

-- | The name of an HTML element, in lower case.
tagName :: Tag -> B.ByteString
tagName = knownName . atomOf

knownName :: Atom -> B.ByteString
knownName (Atom a) = indexSmallArray names a

knownAtoms :: Int
knownAtoms = sizeofSmallArray names
{-# NOINLINE knownAtoms #-}

names :: SmallArray B.ByteString
names =
    smallArrayFromList $
        [BC.pack (map toLower (show t)) | t <- [minBound .. pred Ordinary]]
            ++ BC.words
                "abbr acronym audio bdi bdo canvas cite circle data datalist defs del dfn g ins kbd label \
                \legend line malignmark map mark meter mglyph output path picture polygon polyline progress q rect samp slot \
                \stop text time tspan use video"
            -- no tag can have these: see 'strayKey' in "Text.HTML.Fast.Internal.TreeBuilder"
            ++ ["0cell", "0row", "0group"]
{-# NOINLINE names #-}

{- | The number of a name that all pages have in common, in lower case, or
'noAtom'. The name is looked up by its first eight bytes, which for most is
all of it.
-}
knownAtom :: B.ByteString -> Atom
knownAtom n = go (slotOf key)
  where
    key = prefix n
    go i
        | a < 0 = noAtom
        | indexPrimArray tableKeys i == key && same (knownName (Atom a)) = Atom a
        | otherwise = go (nextSlot i)
      where
        a = indexPrimArray tableAtoms i
    same known
        | B.length n > 8 = n == known
        | otherwise = B.length n == B.length known

-- | The first eight bytes.
prefix :: B.ByteString -> Word64
prefix n = go 0 0
  where
    len = min 8 (B.length n)
    go i !acc
        | i >= len = acc
        | otherwise = go (i + 1) (unsafeShiftL acc 8 .|. fromIntegral (BU.unsafeIndex n i))

-- The names never change, so nothing in a page can make this table slow.
slotOf :: Word64 -> Int
slotOf key = fromIntegral (unsafeShiftR (key * 0x9E3779B97F4A7C15) 54)

nextSlot :: Int -> Int
nextSlot i = (i + 1) .&. 1023

tableKeys :: PrimArray Word64
tableKeys = generatePrimArray 1024 \i ->
    let a = indexPrimArray tableAtoms i in if a < 0 then 0 else prefix (knownName (Atom a))
{-# NOINLINE tableKeys #-}

tableAtoms :: PrimArray Int
tableAtoms = runPrimArray do
    t <- newPrimArray 1024
    setPrimArray t 0 1024 (-1)
    for_ [0 .. knownAtoms - 1] \a -> do
        let free i = readPrimArray t i >>= \x -> if x < 0 then pure i else free (nextSlot i)
        i <- free (slotOf (prefix (knownName (Atom a))))
        writePrimArray t i a
    pure t
{-# NOINLINE tableAtoms #-}

-- | One bit for each 'Tag', of which there are fewer than 128.
data TagSet = TagSet !Word64 !Word64

noTags :: TagSet
noTags = TagSet 0 0

tags :: [Tag] -> TagSet
tags = foldr insert noTags

insert :: Tag -> TagSet -> TagSet
insert t (TagSet a b)
    | i < 64 = TagSet (a .|. unsafeShiftL 1 i) b
    | otherwise = TagSet a (b .|. unsafeShiftL 1 (i - 64))
  where
    i = fromEnum t

without :: Tag -> TagSet -> TagSet
without t (TagSet a b)
    | i < 64 = TagSet (clearBit a i) b
    | otherwise = TagSet a (clearBit b (i - 64))
  where
    i = fromEnum t

member :: Tag -> TagSet -> Bool
member t (TagSet a b)
    | i < 64 = testBit a i
    | otherwise = testBit b (i - 64)
  where
    i = fromEnum t
