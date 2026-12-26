{- | The SAX interface of "Text.XML.Fast.SAX" with callbacks that do IO,
to act on a document while it is parsed: to store each record of a large
file as soon as it is read, for instance.

Meant to be imported qualified, as its names are those of
"Text.XML.Fast.SAX":

@
import Text.XML.Fast.File (mapFile)
import qualified Text.XML.Fast.SAX.IO as SAXIO

main :: IO ()
main = do
    input <- mapFile "orders.xml"
    r <- SAXIO.forEachElement (\\depth n -> depth == 1 && n == "order") store input
    either (fail . renderError) pure r
@

The callbacks run as the parser reaches each part of the document, so
they may already have run for the beginning of a document that turns out
to be malformed further on: when the result is an error, undo what they
did or treat it as incomplete. To stop early, throw an exception from a
callback: it propagates out of the parse.
-}
module Text.XML.Fast.SAX.IO (
    -- * Events
    Handler (..),
    defaultHandler,
    fold,
    foldWith,

    -- * Subtrees
    forEachElement,
    forEachElementWith,
) where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import FlatParse.Stateful (ParserIO, runParserIO)

import Text.XML.Fast.Internal.Encoding (prepare)
import Text.XML.Fast.Internal.Monad (Env, PErr, runTopIO)
import Text.XML.Fast.Internal.SAX
import Text.XML.Fast.Types

{- | Callbacks, as in "Text.XML.Fast.SAX" but in IO. The state returned is
forced to WHNF after every event.
-}
data Handler s = Handler
    { onStartElement :: s -> B.ByteString -> [Attribute] -> IO s
    , onEndElement :: s -> B.ByteString -> IO s
    , onText :: s -> B.ByteString -> IO s
    , onCData :: s -> B.ByteString -> IO s
    , onComment :: s -> B.ByteString -> IO s
    -- ^ also called for comments in the prolog and epilog
    , onInstruction :: s -> Instruction -> IO s
    -- ^ also called for processing instructions in the prolog and epilog
    , onProlog :: s -> Prolog -> IO s
    -- ^ called once, before the root element
    }

-- | A handler that ignores every event.
defaultHandler :: Handler s
defaultHandler =
    Handler
        { onStartElement = \s _ _ -> pure s
        , onEndElement = \s _ -> pure s
        , onText = \s _ -> pure s
        , onCData = \s _ -> pure s
        , onComment = \s _ -> pure s
        , onInstruction = \s _ -> pure s
        , onProlog = \s _ -> pure s
        }

-- | Run the callbacks on the events of a document, with 'defaultParseOptions'.
fold :: Handler s -> s -> B.ByteString -> IO (Either XmlError s)
fold = foldWith defaultParseOptions
{-# INLINE fold #-}

-- | 'fold' with the given options.
foldWith :: ParseOptions -> Handler s -> s -> B.ByteString -> IO (Either XmlError s)
-- a lambda, so that this is inlined (and the parser specialised to the
-- callbacks) also where the input is not given yet: three times as fast
foldWith opts h s0 = \input -> run opts (events h) s0 input
{-# INLINE foldWith #-}

events :: Handler s -> Events (ParserIO Env PErr) s
events h =
    ioEvents
        { evStart = \s n as -> liftIO (onStartElement h s n as)
        , evEnd = \s n -> liftIO (onEndElement h s n)
        , evText = \s t -> liftIO (onText h s t)
        , evCData = \s t -> liftIO (onCData h s t)
        , evComment = \s t -> liftIO (onComment h s t)
        , evInstruction = \s i -> liftIO (onInstruction h s i)
        , evProlog = \s p -> liftIO (onProlog h s p)
        }
{-# INLINE events #-}

{- | Run an action on each selected element, parsed into an 'Element', as
'Text.XML.Fast.SAX.foldElements' does: the function gets the depth of an
element (the root is at 0) and its name. Only the element being handled
is in memory, however long the document.
-}
forEachElement ::
    (Int -> B.ByteString -> Bool) -> (Element -> IO ()) -> B.ByteString -> IO (Either XmlError ())
forEachElement = forEachElementWith defaultParseOptions

-- | 'forEachElement' with the given options.
forEachElementWith ::
    ParseOptions -> (Int -> B.ByteString -> Bool) -> (Element -> IO ()) -> B.ByteString -> IO (Either XmlError ())
forEachElementWith opts select act =
    run opts ioEvents{evSelect = select, evSubtree = \_ e -> liftIO (act e)} ()

-- | Ignore every event, in IO.
ioEvents :: Events (ParserIO Env PErr) s
ioEvents = ignoring \p env n txt -> liftIO (runParserIO p env n txt)
{-# INLINE ioEvents #-}

run :: ParseOptions -> Events (ParserIO Env PErr) s -> s -> B.ByteString -> IO (Either XmlError s)
run opts ev s0 input = case prepare opts input of
    Left err -> pure (Left err)
    Right (env, bytes, fix) -> either (Left . fix) Right <$> runTopIO (document ev s0) env bytes
{-# INLINE run #-}
