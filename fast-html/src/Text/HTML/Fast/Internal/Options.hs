-- | What both trees need to know about the input.
module Text.HTML.Fast.Internal.Options (
    ParseOptions (..),
    defaultParseOptions,
    Context (..),
) where

import Data.ByteString (ByteString)

newtype ParseOptions = ParseOptions
    { optScripting :: Bool
    {- ^ Whether to read the page as a browser that runs scripts does. The
    content of a @noscript@ is then one piece of text. Scripts are never
    run.
    -}
    }
    deriving (Eq, Show)

-- | Scripting is off, so that what is in a @noscript@ is part of the tree.
defaultParseOptions :: ParseOptions
defaultParseOptions = ParseOptions{optScripting = False}

-- | The name of the element that a fragment is for.
data Context
    = InHtml ByteString
    | -- | An element of SVG, such as @InSvg "svg"@, with its name as SVG writes it.
      InSvg ByteString
    | -- | An element of MathML. An @annotation-xml@ is taken to have no @encoding@.
      InMathML ByteString
    deriving (Eq, Show)
