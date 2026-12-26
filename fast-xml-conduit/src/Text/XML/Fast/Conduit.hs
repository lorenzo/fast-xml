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
import Data.Conduit (await)
import Data.Conduit.Internal (ConduitT (..), Pipe (HaveOutput))
import Data.List qualified as List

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
            Nothing -> case endOfInputWith collect [] p of
                (evs, r) -> yieldReversed evs (maybe (pure ()) throwM r)
            Just chunk -> pieces p chunk
    -- the events of a piece of a chunk are all in memory at once: with small
    -- pieces, they stay in the processor's cache
    pieces p chunk
        | B.null chunk = go p
        | otherwise = case feedWith collect [] p (B.take pieceSize chunk) of
            (evs, r) -> yieldReversed evs (either throwM (\p' -> pieces p' (B.drop pieceSize chunk)) r)
    pieceSize = 16384
    collect evs e = e : evs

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
                (es, r) -> yieldReversed es (maybe (pure ()) throwM r)
            Just chunk -> case feedWith collect [] p chunk of
                (es, r) -> yieldReversed es (either throwM go r)
    collect es = \case
        EventElement e -> e : es
        _ -> es

{- | Yield a list, last element first, and go on. Builds the outputs from the
end, with no list in the right order in between. What comes after them is
not evaluated until they are consumed: it may parse more input.
-}
yieldReversed :: [o] -> ConduitT i o m r -> ConduitT i o m r
yieldReversed [] rest = rest
yieldReversed (o : os) (ConduitT rest) = ConduitT (\k -> List.foldl' HaveOutput (HaveOutput (rest k) o) os)
