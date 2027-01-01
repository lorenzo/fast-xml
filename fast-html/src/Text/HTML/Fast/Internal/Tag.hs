-- | The elements that HTML has rules for, as something quicker to compare than names.
module Text.HTML.Fast.Internal.Tag (
    Tag (..),
    tagOf,

    -- * Sets
    TagSet,
    tags,
    noTags,
    member,
    insert,
    overlap,
) where

import Data.Bits
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Map.Strict qualified as M
import Data.Word (Word64)

{- | What an element is to the tree builder: an HTML element with this name, or
one of the last five.
-}
data Tag
    = A | Address | Applet | Area | Article | Aside | B | Base | Basefont | Bgsound | Big
    | Blockquote | Body | Br | Button | Caption | Center | Code | Col | Colgroup | Dd
    | Details | Dialog | Dir | Div | Dl | Dt | Em | Embed | Fieldset | Figcaption | Figure
    | Font | Footer | Form | Frame | Frameset | H1 | H2 | H3 | H4 | H5 | H6 | Head | Header
    | Hgroup | Hr | Html | I | Iframe | Image | Img | Input | Keygen | Li | Link | Listing
    | Main | Marquee | Math | Menu | Meta | Nav | Nobr | Noembed | Noframes | Noscript
    | Object | Ol | Optgroup | Option | P | Param | Plaintext | Pre | Rb | Rp | Rt | Rtc
    | Ruby | S | Script | Search | Section | Select | Small | Source | Strike | Strong
    | Style | Summary | Svg | Table | Tbody | Td | Template | Textarea | Tfoot | Th | Thead
    | Title | Tr | Track | Tt | U | Ul | Wbr | Xmp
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
    deriving (Eq, Ord, Enum, Bounded, Show)

-- | The tag of an HTML element with this name, in lower case.
tagOf :: B.ByteString -> Tag
tagOf n = M.findWithDefault Ordinary n byName

byName :: M.Map B.ByteString Tag
byName = M.fromList [(BC.pack (map toLower (show t)), t) | t <- [minBound .. pred Ordinary]]
{-# NOINLINE byName #-}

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

member :: Tag -> TagSet -> Bool
member t (TagSet a b)
    | i < 64 = testBit a i
    | otherwise = testBit b (i - 64)
  where
    i = fromEnum t

-- | Whether the sets have a tag in common.
overlap :: TagSet -> TagSet -> Bool
overlap (TagSet a b) (TagSet c d) = a .&. c /= 0 || b .&. d /= 0
