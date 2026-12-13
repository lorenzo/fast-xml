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
module Text.XML.Fast
  ( module Text.XML.Fast.Types
  , module Text.XML.Fast.Parser
  , module Text.XML.Fast.Render
  , module Text.XML.Fast.Query
  ) where

import Text.XML.Fast.Parser
import Text.XML.Fast.Query
import Text.XML.Fast.Render
import Text.XML.Fast.Types
