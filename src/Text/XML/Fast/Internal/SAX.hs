{- | The grammar of the SAX interfaces, over callbacks that run in the
parser itself: pure ones for "Text.XML.Fast.SAX", IO actions for
"Text.XML.Fast.SAX.IO". Same structure as the content loop of
"Text.XML.Fast.Internal.DOM" (which explains @entityBody@).
-}
module Text.XML.Fast.Internal.SAX (
    Events (..),
    noEvents,
    ignoring,
    document,
    textRun,
) where

import Data.ByteString qualified as B
import FlatParse.Stateful (ParserT, Result, local, runParser)
import FlatParse.Stateful qualified as FP

import Text.XML.Fast.Internal.DOM (elementNamed)
import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Internal.Prolog
import Text.XML.Fast.Types

{- | What to do at each event. The state is forced to WHNF after each one.

An element for which 'evSelect' (given its depth, the root being at 0,
and its name) is True is not reported event by event: it is parsed into
an 'Element', which goes to 'evSubtree'.

The callbacks run in @m@, the parser itself: pure ('FP.Parser') or in IO
('FP.ParserIO'). Entity replacement text is parsed as a buffer of its
own, with 'evRunEntity', which differs between the two.
-}
data Events m s = Events
    { evStart :: s -> B.ByteString -> [Attribute] -> m s
    , evEnd :: s -> B.ByteString -> m s
    , evText :: s -> B.ByteString -> m s
    , evCData :: s -> B.ByteString -> m s
    , evComment :: s -> B.ByteString -> m s
    , evInstruction :: s -> Instruction -> m s
    , evProlog :: s -> Prolog -> m s
    , evSelect :: Int -> B.ByteString -> Bool
    , evSubtree :: s -> Element -> m s
    , evRunEntity :: forall a. m a -> Env -> Int -> B.ByteString -> m (Result PErr a)
    }

-- | Ignore every event and select no element, in a pure parser.
noEvents :: Events (FP.Parser Env PErr) s
noEvents = ignoring \p env n txt -> pure (runParser p env n txt)

{- | Ignore every event and select no element, in a parser that runs
entity replacement text this way.
-}
ignoring :: (Monad m) => (forall a. m a -> Env -> Int -> B.ByteString -> m (Result PErr a)) -> Events m s
ignoring run =
    Events
        { evStart = \s _ _ -> pure s
        , evEnd = \s _ -> pure s
        , evText = \s _ -> pure s
        , evCData = \s _ -> pure s
        , evComment = \s _ -> pure s
        , evInstruction = \s _ -> pure s
        , evProlog = \s _ -> pure s
        , evSelect = \_ _ -> False
        , evSubtree = \s _ -> pure s
        , evRunEntity = run
        }
-- so that the record is known where the callbacks are: otherwise the grammar
-- cannot be specialised to them
{-# INLINE ignoring #-}

document :: forall st s. Events (ParserT st Env PErr) s -> s -> ParserT st Env PErr s
document ev s0 = do
    let Grammar element _ = grammar ev
        miscs !s [] = pure s
        miscs !s (MiscComment c : rest) = evComment ev s c >>= \s' -> miscs s' rest
        miscs !s (MiscInstruction i : rest) = evInstruction ev s i >>= \s' -> miscs s' rest
    (pro, env) <- prolog
    !s1 <- evProlog ev s0 pro
    !s2 <- miscs s1 (prologBefore pro ++ prologAfter pro)
    local (const env) do
        rootOpener
        !s3 <- element 0 s2
        epi <- documentEnd
        miscs s3 epi
{-# INLINE document #-}

{- | A run of character data and references (no @<@) that is all of the
input, in content whose children are at depth @depth@: the streaming
parser hands each such run to this, as its own buffer. Entities with
markup are expanded as in 'document'.
-}
textRun :: forall st s. Events (ParserT st Env PErr) s -> Int -> s -> ParserT st Env PErr s
textRun ev depth s = let Grammar _ content = grammar ev in content depth True s []
{-# INLINE textRun #-}

-- | The two mutually recursive loops of the grammar.
data Grammar st s
    = Grammar
        (Int -> s -> ParserT st Env PErr s)
        (Int -> Bool -> s -> [B.ByteString] -> ParserT st Env PErr s)

{- | The loops, for these events. Inlined into each front end, so that the
loops are specialised to its events: as top-level functions taking the
events as an argument, they were much slower.
-}
grammar :: forall st s. Events (ParserT st Env PErr) s -> Grammar st s
grammar ev = Grammar element content
  where
    -- after @<@: an element at depth @depth@
    element :: Int -> s -> ParserT st Env PErr s
    element depth s = do
        n <- name
        if evSelect ev depth n
            then elementNamed n >>= evSubtree ev s
            else do
                attrs <- startTagAttrs n
                empty <- startTagEnd
                !s1 <- evStart ev s n attrs
                if empty
                    then evEnd ev s1 n
                    else do
                        !s2 <- content (depth + 1) False s1 []
                        endTag n
                        evEnd ev s2 n

    -- the content of an element, whose children are at depth @depth@
    content :: Int -> Bool -> s -> [B.ByteString] -> ParserT st Env PErr s
    content depth entityBody s0 chunks0 = go s0 chunks0
      where
        emit s [] = pure s
        emit s [t] = evText ev s t
        emit s ts = evText ev s (B.concat (reverse ts))
        go !s chunks = do
            t <- charData
            let !chunks' = if B.null t then chunks else t : chunks
            c <- peekByte
            case c of
                0x3C ->
                    markupKind >>= \case
                        MStartTag -> do
                            !s' <- emit s chunks'
                            !s'' <- element depth s'
                            go s'' []
                        MEndTag
                            | entityBody -> failAt "end tag without matching start tag in entity replacement text"
                            | otherwise -> emit s chunks'
                        MComment -> do
                            x <- comment
                            !s' <- emit s chunks'
                            !s'' <- evComment ev s' x
                            go s'' []
                        MCData -> do
                            x <- cdataSection
                            !s' <- emit s chunks'
                            !s'' <- evCData ev s' x
                            go s'' []
                        MPI -> do
                            i <- instruction
                            !s' <- emit s chunks'
                            !s'' <- evInstruction ev s' i
                            go s'' []
                0x26 ->
                    reference >>= \case
                        RefCode code -> go s (encodeChar code : chunks')
                        RefEntity n -> do
                            (txt, simple) <- lookupGeneral n
                            if simple
                                then do
                                    countExpansion (B.length txt)
                                    -- an empty entity adds no text (no empty text event)
                                    go s (if B.null txt then chunks' else txt : chunks')
                                else do
                                    !s1 <- emit s chunks'
                                    !s' <- withEntity n txt (content depth True s1 [])
                                    go s' []
                0x0D -> do
                    lf <- lineEnd
                    go s (encodeChar lf : chunks')
                -1
                    | entityBody -> emit s chunks'
                    | otherwise -> failAt "unexpected end of input: unclosed element"
                _ -> failAt "illegal character in content"

        -- 'withEntityText', with the runner of the events
        withEntity ename txt p = do
            (env', n') <- enterEntity ename txt
            r <- evRunEntity ev (p <* entityEnd) env' n' txt
            entityResult ename r
{-# INLINE grammar #-}
