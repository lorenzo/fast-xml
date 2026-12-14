{- | A SAX-style interface: fold over the structure of a document without
building a tree. Performs exactly the same well-formedness checks and
entity processing as the DOM parser.

@
countElements :: ByteString -> Either XmlError Int
countElements = fold defaultHandler { onStartElement = \\n _ _ -> n + 1 } 0
@

To parse a file too large to read into memory, map it with
'Text.XML.Fast.File.mapFile'. For callbacks that do IO (writing each
record to a database, say), see "Text.XML.Fast.SAX.IO".
-}
module Text.XML.Fast.SAX (
    -- * Events
    Handler (..),
    defaultHandler,
    fold,
    foldWith,

    -- * Subtrees
    -- $subtrees
    foldElements,
    foldElementsWith,
) where

import Data.ByteString qualified as B

import FlatParse.Stateful qualified as FP
import Text.XML.Fast.Internal.Encoding (prepare)

import Text.XML.Fast.Internal.Monad (Env, PErr, runTop)
import Text.XML.Fast.Internal.SAX
import Text.XML.Fast.Types

{- | Callbacks. The accumulator is forced to WHNF after every event.

Strings passed to callbacks may be slices of the input: keeping one in
the accumulator keeps the whole input alive. See "Text.XML.Fast#memory".

Character data is reported in maximal runs, except that the expansion of
an entity containing markup may split a run into several 'onText' events.
-}
data Handler s = Handler
    { onStartElement :: s -> B.ByteString -> [Attribute] -> s
    , onEndElement :: s -> B.ByteString -> s
    , onText :: s -> B.ByteString -> s
    , onCData :: s -> B.ByteString -> s
    , onComment :: s -> B.ByteString -> s
    -- ^ also called for comments in the prolog and epilog
    , onInstruction :: s -> Instruction -> s
    -- ^ also called for processing instructions in the prolog and epilog
    , onProlog :: s -> Prolog -> s
    -- ^ called once, before the root element
    }

-- | A handler that ignores every event.
defaultHandler :: Handler s
defaultHandler =
    Handler
        { onStartElement = \s _ _ -> s
        , onEndElement = const
        , onText = const
        , onCData = const
        , onComment = const
        , onInstruction = const
        , onProlog = const
        }

-- | Fold over the events of a document, with 'defaultParseOptions'.
fold :: Handler s -> s -> B.ByteString -> Either XmlError s
fold = foldWith defaultParseOptions

-- | 'fold' with the given options.
foldWith :: ParseOptions -> Handler s -> s -> B.ByteString -> Either XmlError s
foldWith opts h s0 input = do
    (env, bytes, fix) <- prepare opts input
    either (Left . fix) Right (runTop (document (events h) s0) env bytes)
{-# INLINE foldWith #-}

events :: Handler s -> Events (FP.Parser Env PErr) s
events h =
    noEvents
        { evStart = \s n as -> pure $! onStartElement h s n as
        , evEnd = \s n -> pure $! onEndElement h s n
        , evText = \s t -> pure $! onText h s t
        , evCData = \s t -> pure $! onCData h s t
        , evComment = \s t -> pure $! onComment h s t
        , evInstruction = \s i -> pure $! onInstruction h s i
        , evProlog = \s p -> pure $! onProlog h s p
        }
{-# INLINE events #-}

{- $subtrees
A large document is often a long list of records under the root. Rather
than reassemble each record from events, you can have it parsed into an
'Element' and handle one record at a time: only the record being handled
is in memory, however long the document.

@
-- the total of the \"price\" attributes of the \<item\> children of the root
total :: ByteString -> Either XmlError Double
total = foldElements (\\depth n -> depth == 1 && n == "item") add 0
  where
    add acc e = acc + maybe 0 (read . BC.unpack) (lookupAttr "price" e)
@
-}

{- | Fold over the selected elements, each parsed into an 'Element'. The
function gets the depth of an element (the root is at 0, its children at
1, and so on) and its name, and selects the elements to parse. A selected
element is not searched for more: the elements selected are those
outside one another. Everything else is skipped, though checked as
thoroughly as by 'Text.XML.Fast.Parser.parse'.

The elements may keep the input alive (see "Text.XML.Fast#memory"): copy
what you keep from them.
-}
foldElements ::
    (Int -> B.ByteString -> Bool) -> (s -> Element -> s) -> s -> B.ByteString -> Either XmlError s
foldElements = foldElementsWith defaultParseOptions

-- | 'foldElements' with the given options.
foldElementsWith ::
    ParseOptions -> (Int -> B.ByteString -> Bool) -> (s -> Element -> s) -> s -> B.ByteString -> Either XmlError s
foldElementsWith opts select f s0 input = do
    (env, bytes, fix) <- prepare opts input
    either (Left . fix) Right (runTop (document ev s0) env bytes)
  where
    ev = noEvents{evSelect = select, evSubtree = \s e -> pure $! f s e}
