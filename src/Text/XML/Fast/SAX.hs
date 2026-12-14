{- | A SAX-style interface: fold over the structure of a document without
building a tree. Performs exactly the same well-formedness checks and
entity processing as the DOM parser.

@
countElements :: ByteString -> Either XmlError Int
countElements = fold defaultHandler { onStartElement = \\n _ _ -> n + 1 } 0
@
-}
module Text.XML.Fast.SAX (
    Handler (..),
    defaultHandler,
    fold,
    foldWith,
) where

import Data.ByteString qualified as B
import FlatParse.Stateful (ask, eof, local, (<|>))

import Text.XML.Fast.Internal.Encoding (toUtf8)
import Text.XML.Fast.Internal.Lexer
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

fold :: Handler s -> s -> B.ByteString -> Either XmlError s
fold = foldWith defaultParseOptions

foldWith :: ParseOptions -> Handler s -> s -> B.ByteString -> Either XmlError s
foldWith opts h s0 input = case toUtf8 input of
    Left (off, msg) -> Left (XmlError off 1 (off + 1) msg)
    Right bs -> runTop (document h s0) (initialEnv opts) bs
{-# INLINE foldWith #-}

document :: Handler s -> s -> P s
document h s0 = do
    (pro, env) <- prolog
    let !s1 = onProlog h s0 pro
        !s2 = foldl misc s1 (prologBefore pro ++ prologAfter pro)
    local (const env) do
        c <- peekByte
        if c /= 0x3C
            then failAt "expected the root element"
            else do
                markupKind >>= \case
                    MStartTag -> pure ()
                    _ -> failAt "expected the root element"
                !s3 <- element h s2
                epi <- miscs
                eof <|> failAt "unexpected content after the root element"
                pure $! foldl misc s3 epi
  where
    misc s (MiscComment c) = onComment h s c
    misc s (MiscInstruction i) = onInstruction h s i
{-# INLINE document #-}

element :: Handler s -> s -> P s
element h s = do
    n <- name
    attrs <- startTagRest n
    let !s1 = onStartElement h s n attrs
    empty <- wasEmptyTag
    if empty
        then pure $! onEndElement h s1 n
        else do
            !s2 <- content h False s1 []
            endTag n
            pure $! onEndElement h s2 n

content :: Handler s -> Bool -> s -> [B.ByteString] -> P s
content h inEnt s0 chunks0 = go s0 chunks0
  where
    emit s [] = s
    emit s [t] = onText h s t
    emit s ts = onText h s (B.concat (reverse ts))
    go !s chunks = do
        t <- charData
        let !chunks' = if B.null t then chunks else t : chunks
        c <- peekByte
        case c of
            0x3C ->
                markupKind >>= \case
                    MStartTag -> do
                        let !s' = emit s chunks'
                        s'' <- element h s'
                        go s'' []
                    MEndTag
                        | inEnt -> failAt "end tag without matching start tag in entity replacement text"
                        | otherwise -> pure $! emit s chunks'
                    MComment -> do
                        x <- comment
                        let !s' = emit s chunks'
                        go (onComment h s' x) []
                    MCData -> do
                        x <- cdataSection
                        let !s' = emit s chunks'
                        go (onCData h s' x) []
                    MPI -> do
                        i <- instruction
                        let !s' = emit s chunks'
                        go (onInstruction h s' i) []
            0x26 ->
                reference >>= \case
                    RefCode code -> go s (encodeChar code : chunks')
                    RefEntity n -> do
                        (txt, simple) <- lookupGeneral n
                        if simple
                            then countExpansion (B.length txt) >> go s (txt : chunks')
                            else do
                                let !s0 = emit s chunks'
                                s' <- withEntityText n txt (content h True s0 [])
                                go s' []
            0x0D -> do
                skipBytes 1
                env <- ask
                if envInEntity env
                    then go s ("\r" : chunks')
                    else do
                        n <- peekByte
                        if n == 0x0A then skipBytes 1 else pure ()
                        go s ("\n" : chunks')
            -1
                | inEnt -> pure $! emit s chunks'
                | otherwise -> failAt "unexpected end of input: unclosed element"
            _ -> failAt "illegal character in content"
