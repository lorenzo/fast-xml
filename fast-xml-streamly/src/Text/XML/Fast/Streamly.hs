{- | Parse XML from a stream of 'ByteString' chunks, with the incremental
parser of "Text.XML.Fast.Stream": memory stays bounded by the largest
piece of markup or run of text (or selected element), however long the
document, and the checks and entity processing are those of the rest of
@fast-xml@.

@
import qualified Data.ByteString.Lazy as BL
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.Stream as Stream
import Text.XML.Fast.Streamly

-- count the \<record\> children of the root of a document from standard input
main :: IO ()
main = do
    input <- BL.getContents
    n <- Stream.fold Fold.length
        . elements (\\depth name -> depth == 1 && name == \"record\")
        $ Stream.fromList (BL.toChunks input)
    print n
@

Errors are thrown as 'XmlError' (an 'Control.Exception.Exception'), after
the events before them have been yielded: events go on down the stream
before the end of the document has been checked.
-}
module Text.XML.Fast.Streamly (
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
import Streamly.Data.Stream (Stream)
import Streamly.Data.Stream qualified as Stream
import Streamly.Data.Unfold qualified as Unfold

import Text.XML.Fast.Stream
import Text.XML.Fast.Types (Element, ParseOptions, XmlError (..), defaultParseOptions)

-- | The events of the document, with 'defaultParseOptions'.
events :: (MonadThrow m) => Stream m B.ByteString -> Stream m Event
events = eventsWith (newParser defaultParseOptions)
{-# INLINE events #-}

{- | The events of the document, from this parser: one made with
'newSelectingParser' yields 'EventElement' for the elements it selects.
-}
eventsWith :: (MonadThrow m) => Parser -> Stream m B.ByteString -> Stream m Event
eventsWith p0 = run feed endOfInput id p0 . Stream.unfoldEach (Unfold.lmap pieces Unfold.fromList)
{-# INLINE eventsWith #-}

{- | A chunk in pieces. The events of a piece are all in memory at once: with
small pieces, they stay in the processor's cache.
-}
pieces :: B.ByteString -> [B.ByteString]
pieces chunk
    | B.null chunk = []
    | otherwise = B.take pieceSize chunk : pieces (B.drop pieceSize chunk)
  where
    pieceSize = 16384

{- | The elements selected by a function of their depth (the root is at
0) and name, each with all its content; with 'defaultParseOptions'. The
rest of the document is checked, but not reported.
-}
elements :: (MonadThrow m) => (Int -> B.ByteString -> Bool) -> Stream m B.ByteString -> Stream m Element
elements = elementsWith defaultParseOptions
{-# INLINE elements #-}

-- | 'elements' with the given options.
elementsWith :: (MonadThrow m) => ParseOptions -> (Int -> B.ByteString -> Bool) -> Stream m B.ByteString -> Stream m Element
elementsWith opts sel = run (feedWith collect []) (endOfInputWith collect []) reverse (newSelectingParser opts sel)
  where
    collect es = \case
        EventElement e -> e : es
        _ -> es
{-# INLINE elementsWith #-}

data State m
    = Go Parser (Stream m B.ByteString)
    | Throw XmlError
    | Finished

-- | Feed the chunks to the parser, yielding what each one completes.
run ::
    (MonadThrow m) =>
    (Parser -> B.ByteString -> (r, Either XmlError Parser)) ->
    (Parser -> (r, Maybe XmlError)) ->
    (r -> [a]) ->
    Parser ->
    Stream m B.ByteString ->
    Stream m a
run step finish out p0 input = Stream.unfoldEach (Unfold.lmap out Unfold.fromList) (Stream.unfoldrM next (Go p0 input))
  where
    next = \case
        Finished -> pure Nothing
        Throw e -> throwM e
        Go p s ->
            Stream.uncons s >>= \case
                Nothing -> case finish p of
                    (r, Nothing) -> pure (Just (r, Finished))
                    (r, Just e) -> pure (Just (r, Throw e))
                Just (chunk, rest) -> case step p chunk of
                    (r, Right p') -> pure (Just (r, Go p' rest))
                    (r, Left e) -> pure (Just (r, Throw e))
{-# INLINE run #-}
