{-# LANGUAGE PatternSynonyms #-}

{- | The same parser as "Text.HTML.Fast", with the compact DOM of @fast-xml@
as its result: the whole tree is in one array of numbers, which refer to the
input. For most pages this is faster than the ordinary tree, and takes less
memory.

@
import qualified Text.HTML.Fast.Compact as H

links :: ByteString -> [ByteString]
links page =
    [ href
    | a \<- H.descendantsNamed "a" (H.root (H.parse page))
    , Just href \<- [H.attr "href" a]
    ]
@

A 'Document' and its 'Node's are those of "Text.XML.Fast.Compact", so this
module has the same functions for them, and a function for one works on the
other. The tree is as "Text.HTML.Fast#tree" says.

All text is decoded while parsing, so 'text' is always a slice: of the input,
or of a buffer with the strings that differ from it. A node keeps both in
memory, and a string the one that it is a slice of.
-}
module Text.HTML.Fast.Compact (
    -- * Parsing
    parse,
    parseWith,
    ParseOptions (..),
    defaultParseOptions,

    -- * Fragments
    parseFragment,
    parseFragmentWith,
    Context (..),

    -- * Where elements are in the page
    parseWithOffsets,
    Offsets,
    tagOffset,

    -- * The tree
    module Text.XML.Fast.Compact,
) where

import Data.ByteString (ByteString)
import Data.Primitive.PrimArray (indexPrimArray)

import Text.HTML.Fast.Internal.Options
import Text.HTML.Fast.Internal.Output (Offsets (..), compactOutput, offsetsOutput)
import Text.HTML.Fast.Internal.TreeBuilder
import Text.HTML.Fast.Tokenizer (preprocess)
import Text.XML.Fast.Compact hiding (parse, parseWith)
import Text.XML.Fast.Internal.Compact (Document (..), Node (..), pattern TagElement)

-- | Parse a page, as 'Text.HTML.Fast.parse' does.
parse :: ByteString -> Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> ByteString -> Document
parseWith opts = buildDocument compactOutput opts . preprocess

-- | Parse HTML that is not a whole page, as 'Text.HTML.Fast.parseFragment' does.
parseFragment :: Context -> ByteString -> [Node]
parseFragment = parseFragmentWith defaultParseOptions

parseFragmentWith :: ParseOptions -> Context -> ByteString -> [Node]
parseFragmentWith opts ctx = children . root . buildFragment compactOutput opts ctx . preprocess

{- | 'parseWith', and where the elements of this tree are in the page, for
messages to those who wrote it. It takes little time more than 'parseWith'.
-}
parseWithOffsets :: ParseOptions -> ByteString -> (Document, Offsets)
parseWithOffsets opts = buildDocument offsetsOutput opts . preprocess

{- | The number of bytes before the start tag of an element, for a node of the
tree that came with these offsets. There is none for an element that the
page has no tag for, nor for other nodes. A copy of an element has that of the
element itself.

The bytes are those of 'Text.HTML.Fast.Tokenizer.preprocess'. That is the page as
it is, unless it has a byte order mark, carriage returns or invalid UTF-8.
-}
tagOffset :: Offsets -> Node -> Maybe Int
tagOffset (Offsets starts) (Node d i)
    | indexPrimArray (cdNodes d) i == TagElement, start >= 0 = Just start
    | otherwise = Nothing
  where
    start = indexPrimArray starts (i `quot` 5)
