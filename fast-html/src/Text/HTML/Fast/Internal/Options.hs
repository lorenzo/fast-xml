-- | What both trees need to know about the input.
module Text.HTML.Fast.Internal.Options (
    ParseOptions (..),
    defaultParseOptions,
    Context (..),
) where

import Data.ByteString (ByteString)

-- | Take 'defaultParseOptions' and change what you need: more may come.
data ParseOptions = ParseOptions
    { optScripting :: !Bool
    {- ^ Whether to read the page as a browser that runs scripts does. The
    content of a @noscript@ is then one piece of text. Scripts are never
    run.
    -}
    , optOmitImplied :: !Bool
    {- ^ Whether to leave out the elements that HTML adds where the page has no
    tag for them: @head@, @body@, @colgroup@, @tbody@ and @tr@. What is in
    them takes their place. So @\<table>\<tr>@ gives a @tr@ right in the
    @table@, while @\<table>\<tbody>\<tr>@ keeps its @tbody@. The root is
    always an @html@ element.
    -}
    , optXhtml :: !Bool
    {- ^ Whether to read some things as XHTML has them, for pages that were
    written as XML but may not be well-formed:

    * @\<title/>@ and @\<a id="x"/>@ are elements without content. In HTML, the
      @/@ means nothing there, and what follows goes inside them.
    * @\<![CDATA[...]]>@ is text everywhere. In HTML, it is a comment outside
      of @svg@ and @math@.

    All else is as in HTML. For XHTML that is well-formed, there is
    "Text.XML.Fast.XHTML".
    -}
    , optStrayCells :: !Bool
    {- ^ Whether to keep @td@, @th@, @tr@, @tbody@, @thead@, @tfoot@ and @caption@
    where there is no table, as in a piece that was copied from one. HTML
    ignores these tags there, so that the texts of the cells run together.
    With this they are elements where they stand. As in a table, each ends
    one of its kind before it, and nothing is added around them. Tables are
    read as ever.
    -}
    , optMaxCopied :: !(Maybe Int)
    {- ^ How many copies of elements and attributes to make, about, for pages
    that you do not trust. Formatting elements that were not closed are
    repeated in each paragraph that follows, so a small page can have a huge
    tree. After this many, they are not repeated any more, and an end tag in
    the wrong place closes all that is in its element. No text is lost.

    A page that is not made for it needs few copies for its size, so the
    size of the page in bytes is a good limit.
    -}
    }
    deriving (Eq, Show)

-- | All of them off: what the standard says for a browser without scripting.
defaultParseOptions :: ParseOptions
defaultParseOptions =
    ParseOptions
        { optScripting = False
        , optOmitImplied = False
        , optXhtml = False
        , optStrayCells = False
        , optMaxCopied = Nothing
        }

-- | The name of the element that a fragment is for.
data Context
    = InHtml ByteString
    | -- | An element of SVG, such as @InSvg "svg"@, with its name as SVG writes it.
      InSvg ByteString
    | -- | An element of MathML. An @annotation-xml@ is taken to have no @encoding@.
      InMathML ByteString
    deriving (Eq, Show)
