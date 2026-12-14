{- | Parse XML from a stream of 'ByteString' chunks, with the incremental
parser of "Text.XML.Fast.Stream": memory stays bounded by the largest
piece of markup or run of text (or selected element), however long the
document, and the checks and entity processing are those of the rest of
@fast-xml@.

@
import Conduit
import Data.Conduit.Zlib (ungzip) -- conduit-extra
import Text.XML.Fast (elementAttrs)
import Text.XML.Fast.Conduit

-- the \<record\> children of the root of a gzipped file, one at a time
main :: IO ()
main = runConduitRes $
    sourceFile "dump.xml.gz"
        .| ungzip
        .| elements (\\depth n -> depth == 1 && n == "record")
        .| mapM_C (liftIO . print . elementAttrs)
@

Errors are thrown as 'XmlError' (an 'Control.Exception.Exception'), after
the events before them have been yielded: events reach the rest of the
pipeline before the end of the document has been checked.
-}
module Text.XML.Fast.Conduit (
    -- * Events
    events,
    eventsWith,

    -- * Selected elements
    elements,
    elementsWith,

    -- * Re-exports
    Event (..),
    Parser,
    newParser,
    newSelectingParser,
    XmlError (..),
) where

import Control.Monad.Catch (MonadThrow, throwM)
import Data.ByteString qualified as B
import Data.Conduit (ConduitT, await, yield)

import Text.XML.Fast.Stream
import Text.XML.Fast.Types (Element, ParseOptions, XmlError (..), defaultParseOptions)

-- | The events of the document, with 'defaultParseOptions'.
events :: (MonadThrow m) => ConduitT B.ByteString Event m ()
events = eventsWith (newParser defaultParseOptions)

{- | The events of the document, from this parser: one made with
'newSelectingParser' yields 'EventElement' for the elements it selects.
-}
eventsWith :: (MonadThrow m) => Parser -> ConduitT B.ByteString Event m ()
eventsWith = go
  where
    go p =
        await >>= \case
            Nothing -> case endOfInput p of
                (evs, r) -> mapM_ yield evs >> maybe (pure ()) throwM r
            Just chunk -> case feed p chunk of
                (evs, r) -> mapM_ yield evs >> either throwM go r

{- | The elements selected by a function of their depth (the root is at
0) and name, each with all its content; with 'defaultParseOptions'. The
rest of the document is checked, but not reported.
-}
elements :: (MonadThrow m) => (Int -> B.ByteString -> Bool) -> ConduitT B.ByteString Element m ()
elements = elementsWith defaultParseOptions

-- | 'elements' with the given options.
elementsWith :: (MonadThrow m) => ParseOptions -> (Int -> B.ByteString -> Bool) -> ConduitT B.ByteString Element m ()
elementsWith opts sel = go (newSelectingParser opts sel)
  where
    go p =
        await >>= \case
            Nothing -> case endOfInputWith collect [] p of
                (es, r) -> mapM_ yield (reverse es) >> maybe (pure ()) throwM r
            Just chunk -> case feedWith collect [] p chunk of
                (es, r) -> mapM_ yield (reverse es) >> either throwM go r
    collect es = \case
        EventElement e -> e : es
        _ -> es
