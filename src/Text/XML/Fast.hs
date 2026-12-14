-- | A fast, complete, non-validating XML 1.0 parser.
--
-- @
-- import qualified Text.XML.Fast as X
--
-- main = do
--   input <- Data.ByteString.readFile \"feed.xml\"
--   case X.parse input of
--     Left e -> putStrLn (X.renderError e)
--     Right doc -> mapM_ (print . X.textContent) (X.descendantsNamed \"title\" (X.docRoot doc))
-- @
--
-- Strings in the result point into the input where they can: read
-- "Text.XML.Fast#memory" before keeping parts of a large document.
module Text.XML.Fast
  ( -- * Strings and memory
    -- $memory
    module Text.XML.Fast.Types
  , module Text.XML.Fast.Parser
  , module Text.XML.Fast.Render
  , module Text.XML.Fast.Query
  ) where

import Text.XML.Fast.Parser
import Text.XML.Fast.Query
import Text.XML.Fast.Render
import Text.XML.Fast.Types

-- $memory
-- #memory#
--
-- __In short:__ strings may point into the input, which keeps the input
-- alive. That is free while you work with the document. If you keep a few
-- strings after you are done with it, copy them.
--
-- To be fast, the parsers do not copy what they do not have to. A name,
-- attribute value or piece of text that needed no decoding is returned as a
-- slice of the input: a pointer into the input buffer with an offset and a
-- length. The garbage collector frees whole buffers, never parts of one, so
-- as long as any such slice is reachable the /entire/ input stays in memory,
-- however short the slice.
--
-- What points into the input:
--
-- +------------------------------------------+----------------------------------+
-- | Value                                    | Keeps alive                      |
-- +==========================================+==================================+
-- | names, CDATA, comments, PI data          | the whole input                  |
-- +------------------------------------------+----------------------------------+
-- | text and attribute values with no        | the whole input                  |
-- | references and no carriage returns       |                                  |
-- +------------------------------------------+----------------------------------+
-- | text and attribute values that needed    | usually only their own bytes     |
-- | decoding                                 | (a new buffer)                   |
-- +------------------------------------------+----------------------------------+
-- | 'textContent' of an element with a       | the whole input                  |
-- | single piece of text                     |                                  |
-- +------------------------------------------+----------------------------------+
-- | 'textContent' of an element with several | only its own bytes               |
-- | pieces of text                           |                                  |
-- +------------------------------------------+----------------------------------+
--
-- (\"Usually\": a value made of exactly one entity reference can be a slice
-- of that entity's declaration, which is part of the input too.)
--
-- Strings passed to SAX handlers ("Text.XML.Fast.SAX") follow the same
-- rules. The compact DOM ("Text.XML.Fast.Compact"), including its
-- 'Data.Text.Text' accessors, does too, with two differences: its
-- @textContent@ of an element always builds a new string, and the values it
-- decoded while parsing (such as attribute values with references) share one
-- buffer that holds all of them, which is usually small.
--
-- __When it matters.__ While you hold the document, the input is alive
-- anyway, and slices cost nothing extra. It matters when you drop the
-- document but keep a few strings:
--
-- @
-- titles :: ByteString -> Either XmlError [ByteString]
-- titles input = do                 -- a 20 MB input
--   doc <- parse input
--   pure (map textContent (descendantsNamed \"title\" (docRoot doc)))
--   -- the titles are slices: the 20 MB stay alive as long as they do
-- @
--
-- __The fix__ is to copy what you keep. Each copy holds only its own bytes:
--
-- * one string: 'Data.ByteString.copy' (or 'Data.Text.copy' for 'Data.Text.Text');
-- * a subtree: 'copyElement', which copies all of its strings into one new
--   buffer.
--
-- @
--   pure (map (B.copy . textContent) (descendantsNamed \"title\" (docRoot doc)))
-- @
--
-- Do not copy what you only use while the document is around, or most of
-- the document: then sharing is cheaper than holding the same bytes twice.
--
-- __Spotting it.__ In a heap profile (@+RTS -hT@) the input shows up as one
-- large @ARR_WORDS@ block that stays after you expected it to be freed.
