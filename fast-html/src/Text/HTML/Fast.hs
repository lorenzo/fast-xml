{- | A parser for HTML5. It builds the tree that the HTML standard prescribes,
and so the one that browsers build, for any input at all: there are no
errors.

@
import qualified Text.HTML.Fast as H

links :: ByteString -> [ByteString]
links page =
    [ href
    | a \<- H.descendantsNamed "a" (H.docRoot (H.parse page))
    , Just href \<- [H.attr "href" a]
    ]
@

The tree is that of @fast-xml@, so what works on its 'Document' and 'Element'
works here: "Text.XML.Fast.Query", which this module exports too, and
'Text.XML.Fast.XHTML.renderHtml' to write the page as HTML again, without what
it says there that it leaves out.
-}
module Text.HTML.Fast (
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
    -- $tree
    Document (..),
    Prolog (..),
    Doctype (..),
    ExternalID (..),
    Misc (..),
    Element (..),
    Attribute (..),
    Node (..),
    Instruction (..),
    copyElement,
    module Text.XML.Fast.Query,
) where

import Data.ByteString (ByteString)

import Text.HTML.Fast.Internal.Options
import Text.HTML.Fast.Internal.Tree (freeze)
import Text.HTML.Fast.Internal.TreeBuilder
import Text.HTML.Fast.Tokenizer (preprocess)
import Text.XML.Fast.Query
import Text.XML.Fast.Types hiding (ParseOptions (..), defaultParseOptions)

{- | Parse a page. It should be in UTF-8: what is not valid becomes U+FFFD, and
@\<meta charset>@ is not looked at.
-}
parse :: ByteString -> Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> ByteString -> Document
parseWith opts = buildDocument asDocument (optScripting opts) . preprocess
  where
    asDocument = Built \t root before after -> (\e -> Document before e after) <$> freeze t root

{- | Parse HTML that is not a whole page, like @innerHTML@ of this element does.

> parseFragment (InHtml "div") "<p>One<p>Two"

Where the fragment goes makes a difference: a @\<td>@ is ignored, unless it is
for a @tr@. If in doubt, take @InHtml "body"@.

Nothing else is known of the page that it goes in: this takes it not to be in
quirks mode, and the element not to be in a @form@. A byte order mark at the
start is dropped, as from a page.
-}
parseFragment :: Context -> ByteString -> [Node]
parseFragment = parseFragmentWith defaultParseOptions

parseFragmentWith :: ParseOptions -> Context -> ByteString -> [Node]
parseFragmentWith opts ctx = elementChildren . buildFragment asElement (optScripting opts) ctx . preprocess
  where
    asElement = Built \t root _ _ -> freeze t root

{- $tree
#tree#
How a page becomes one of these:

* There is always an @html@ element with a @head@, and a @body@ or @frameset@,
  whether or not the page has tags for them.
* Elements and attributes have the names that the standard gives them: in
  lower case, except for some in SVG and MathML, such as @foreignObject@ and
  @viewBox@.
* There are no namespaces. An element is of SVG if it is the @svg@ element, or
  in it and not in a @foreignObject@, @desc@ or @title@ of SVG; it is the same with
  MathML. Names with a colon, such as @xlink:href@, are as in the page.
* What is in a @template@ are its children.
* References are decoded, and there are no 'NodeCData's.
* The document has no 'prologDecl'. A doctype without a name has an empty one,
  and one with only a public identifier an empty system identifier.

Strings are UTF-8. They are slices of the input where nothing in them had to
change, and keep all of it in memory: use 'copyElement', or
'Data.ByteString.copy', on what you keep for long. See "Text.XML.Fast#memory".

The standard has pages repeat formatting elements that were not closed, in
each paragraph that follows. A page made for it can so have a tree far
larger than itself, or take seconds to parse. Limit the size of pages that
you do not trust.
-}
