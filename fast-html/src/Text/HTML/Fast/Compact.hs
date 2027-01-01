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

    -- * The tree
    module Text.XML.Fast.Compact,
) where

import Data.ByteString (ByteString)

import Text.HTML.Fast.Internal.Options
import Text.HTML.Fast.Internal.Output (compactOutput)
import Text.HTML.Fast.Internal.TreeBuilder
import Text.HTML.Fast.Tokenizer (preprocess)
import Text.XML.Fast.Compact hiding (parse, parseWith)

-- | Parse a page, as 'Text.HTML.Fast.parse' does.
parse :: ByteString -> Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> ByteString -> Document
parseWith opts = buildDocument compactOutput (optScripting opts) . preprocess

-- | Parse HTML that is not a whole page, as 'Text.HTML.Fast.parseFragment' does.
parseFragment :: Context -> ByteString -> [Node]
parseFragment = parseFragmentWith defaultParseOptions

parseFragmentWith :: ParseOptions -> Context -> ByteString -> [Node]
parseFragmentWith opts ctx = children . root . buildFragment compactOutput (optScripting opts) ctx . preprocess
