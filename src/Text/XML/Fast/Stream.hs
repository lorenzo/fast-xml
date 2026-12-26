{-# LANGUAGE MultiWayIf #-}

{- | Parse a document that arrives in pieces: from a socket, a pipe, a
decompressor, or a file read in chunks. Memory use stays at about the
size of the largest piece of markup or run of text (or of the largest
selected element, see 'newSelectingParser'), however long the document.

This module is the incremental core. The adapters in the
@fast-xml-conduit@ and @fast-xml-streamly@ packages are built on it, and
'foldLazy' and 'foldHandle' below cover lazy 'BL.ByteString's and handles.
For a file on disk, 'Text.XML.Fast.File.mapFile' with "Text.XML.Fast.SAX"
is an alternative of about the same speed.

@
-- count the elements of a document read from standard input
main = do
    r <- foldHandle (newParser defaultParseOptions) count 0 stdin
    print r
  where
    count n (EventStart _ _) = pure (n + 1)
    count n _ = pure n
@

The checks and entity processing are those of "Text.XML.Fast.SAX", with
the same events in the same order. Some differences:

* Events are produced as the input arrives, so the events of the start
  of a document come before an error later in it is found.
* For a malformed document, the error reported may differ from the one
  the other parsers report (they check the encoding of the whole input
  first, for one).
* The entity expansion limit grows with the input read so far
  ('optEntityExpansionRatio' bytes per byte), not with the whole input.
-}
module Text.XML.Fast.Stream (
    -- * Events
    Event (..),

    -- * Incremental parsing
    Parser,
    newParser,
    newSelectingParser,
    feed,
    endOfInput,
    feedWith,
    endOfInputWith,

    -- * Drivers
    foldChunks,
    foldLazy,
    foldHandle,
    chunkSize,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.List qualified as List
import FlatParse.Stateful (Result (..), local, runParser)
import FlatParse.Stateful qualified as FP
import System.IO (Handle)

import Text.XML.Fast.Internal.DOM (elementNamed)
import Text.XML.Fast.Internal.Encoding
import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Internal.Monad (expansionLimit)
import Text.XML.Fast.Internal.Prolog (prolog, rootOpener)
import Text.XML.Fast.Internal.SAX (Events (..), noEvents, textRun)
import Text.XML.Fast.Types

{- | What the parser found next. Strings are slices of the input received
(copy what you keep, see "Text.XML.Fast#memory").

Character data is reported in maximal runs, except that the expansion of
an entity containing markup may split a run, as in "Text.XML.Fast.SAX".
-}
data Event
    = -- | once, before the root element; followed by an event for each of its comments and processing instructions
      EventProlog Prolog
    | EventStart B.ByteString [Attribute]
    | EventEnd B.ByteString
    | EventText B.ByteString
    | EventCData B.ByteString
    | EventComment B.ByteString
    | EventInstruction Instruction
    | -- | an element selected with 'newSelectingParser', with all its content
      EventElement Element
    deriving (Eq, Show)

{- | The state of a parse: what was received and not yet parsed (at most
an unfinished piece of markup or text, or an unfinished selected
element), the open elements, and the declarations of the document.
-}
data Parser = Parser
    { pOpts :: ParseOptions
    , pSelect :: Maybe (Int -> B.ByteString -> Bool)
    -- ^ none for 'newParser', which then calls no function at each element
    , pDecoder :: Decoder
    , pReceived :: Int
    -- ^ bytes of input received
    , pBuf :: B.ByteString
    -- ^ UTF-8 not parsed yet
    , pPending :: [B.ByteString]
    -- ^ UTF-8 received after 'pBuf', most recent first, not yet appended to it
    , pPendingLen :: Int
    , pTrack :: Track
    , pPhase :: Phase
    , pEnv :: Env
    , pCount :: Int
    -- ^ bytes expanded so far (flatparse's state)
    , pCredit :: Int
    -- ^ bytes of an unfinished piece of input that may still be parsed again (see 'feedWith')
    }

data Decoder
    = {- | waiting for enough of the start to choose the codec: the bytes so
      far, most recent first, how many, and the first few of them
      -}
      Detecting [B.ByteString] Int B.ByteString
    | -- | the codec, and the bytes of a split character, at this input offset
      Decoding Codec B.ByteString Int

-- | Where 'pBuf' starts: input offset, line ends before it, characters on its line before it.
data Track = Track Int Int Int

data Phase
    = PProlog
    | -- | the open elements, innermost first, and how many (none: before the root)
      PContent Open Int
    | PEpilogue

-- | The names of the open elements, innermost first.
data Open = Root | Open {-# UNPACK #-} !B.ByteString !Open

-- | A parser at the start of a document.
newParser :: ParseOptions -> Parser
newParser opts = parserWith opts Nothing

{- | A parser that reports the elements selected by a function of their
depth (the root is at 0) and name as one 'EventElement' each, with all
their content, instead of event by event. Elements inside a selected
element are not searched. For a document that is a long list of records,
this hands over one record at a time, while only that record is held in
memory.
-}
newSelectingParser :: ParseOptions -> (Int -> B.ByteString -> Bool) -> Parser
newSelectingParser opts sel = parserWith opts (Just sel)

parserWith :: ParseOptions -> Maybe (Int -> B.ByteString -> Bool) -> Parser
parserWith opts sel =
    Parser
        { pOpts = opts
        , pSelect = sel
        , pDecoder = Detecting [] 0 B.empty
        , pReceived = 0
        , pBuf = B.empty
        , pPending = []
        , pPendingLen = 0
        , pTrack = Track 0 0 0
        , pPhase = PProlog
        , pEnv = initialEnv opts 0
        , pCount = 0
        , pCredit = 0
        }

{- | Give the parser the next piece of input, of any size. Returns the
events it completes, and the parser to continue with, or the error found
(after the events before it). An error in markup that reaches the end of
the input so far is reported once more input (or 'endOfInput') shows it
is not just unfinished.
-}
feed :: Parser -> B.ByteString -> ([Event], Either XmlError Parser)
feed p chunk = case feedWith (flip (:)) [] p chunk of
    (evs, r) -> (reverse evs, r)

{- | 'feed', folding over the events instead of returning them: the
fastest way to use the parser (the events need not be built at all when
the function is known where this is called).
-}
feedWith :: (s -> Event -> s) -> s -> Parser -> B.ByteString -> (s, Either XmlError Parser)
feedWith f s0 p0 chunk
    | B.null chunk = (s0, Right p0)
    | otherwise = case decoded of
        -- an encoding error: first the events of what decoded before it
        (p', Just e) -> case go s0 p' of
            (s, Left e') -> (s, Left e')
            (s, Right _) -> (s, Left e)
        (p', Nothing)
            -- parse again once the new input is as long as the unfinished
            -- part, so that a long piece of markup or text is scanned a
            -- bounded number of times, not once per chunk
            | B.length old <= 4096 || new >= B.length old -> joined p'
            -- or sooner, if what arrived may finish it, while there is credit
            -- for it (eight bytes per byte received): a finished piece is then
            -- reported without waiting for more input, and the rescans still
            -- cost at most eight times the input
            | pCredit p' >= cost && any mayFinish (pPending p') -> go s0 p'{pCredit = pCredit p' - cost}
            | otherwise -> (s0, Right p')
          where
            old = pBuf p'
            new = pPendingLen p'
            cost = B.length old + new
  where
    mayFinish b = B.elem 0x3E b || B.elem 0x3C b
    -- What was left over usually ends soon after the start of the new
    -- chunk: parse it with only that much of the chunk appended, then go on
    -- in the chunk itself, instead of copying all of it. If it does not
    -- end there, append the rest too.
    joined q
        | [x] <- pPending q
        , not (B.null (pBuf q))
        , B.length x >= 4 * seam =
            let k = utf8Boundary x seam
             in case go s0 q{pBuf = pBuf q <> B.take k x, pPending = [], pPendingLen = 0} of
                    (s, Right q')
                        | resume >= 0 -> go s q'{pBuf = B.drop resume x}
                        | otherwise -> go s q'{pPending = [B.drop k x], pPendingLen = B.length x - k}
                      where
                        -- where in the chunk the parser stopped: negative if before it
                        resume = k - B.length (pBuf q')
                    failed -> failed
        | otherwise = go s0 q
    -- one copy of the parser for this @f@, however many times it is called here
    go s q = run f s False q
    {-# NOINLINE go #-}
    -- the last place to cut between two characters, up to @k@
    utf8Boundary x k
        | k > 0 && BU.unsafeIndex x k >= 0x80 && BU.unsafeIndex x k < 0xC0 = utf8Boundary x (k - 1)
        | otherwise = k
    p = p0{pReceived = pReceived p0 + B.length chunk, pCredit = pCredit p0 + 8 * B.length chunk}
    decoded = case pDecoder p of
        Detecting raw n hd ->
            let hd' = if B.length hd < 16 then B.take 16 (hd <> chunk) else hd
             in decode False p{pDecoder = Detecting (chunk : raw) (n + B.length chunk) hd'}
        Decoding{} -> push chunk p
{-# INLINE feedWith #-}

{- | Tell the parser the input has ended. Returns the last events, and the
error if the document is not complete and well-formed.
-}
endOfInput :: Parser -> ([Event], Maybe XmlError)
endOfInput p = case endOfInputWith (flip (:)) [] p of
    (evs, r) -> (reverse evs, r)

-- | 'endOfInput', folding over the events (see 'feedWith').
endOfInputWith :: (s -> Event -> s) -> s -> Parser -> (s, Maybe XmlError)
endOfInputWith f s0 p0 = case decode True p0 of
    (p, Just e) -> case run f s0 False p of
        (s, Left e') -> (s, Just e')
        (s, Right _) -> (s, Just e)
    (p, Nothing) -> case run f s0 True p of
        (s, Left e) -> (s, Just e)
        (s, Right _) -> (s, Nothing)
{-# INLINE endOfInputWith #-}

{- | Choose the codec once enough of the start has arrived (or the input
ended), and decode what arrived so far. At the end of the input, check
that no split character is left. An error comes with the parser holding
what decoded before it.
-}
decode :: Bool -> Parser -> (Parser, Maybe XmlError)
decode atEnd p = case pDecoder p of
    Detecting raw n hd
        -- a @>@ ends the XML declaration, which may name the encoding: the
        -- older chunks had none
        | atEnd || newestHas raw || (n >= 4096 && not (declaration hd)) ->
            let bytes = B.concat (reverse raw)
             in case detect bytes of
                    Left e -> (p, Just (relocate e))
                    Right (bom, codec) ->
                        let p' = p{pDecoder = Decoding codec B.empty bom, pTrack = Track bom 0 0}
                         in case push (B.drop bom bytes) p' of
                                (p'', Nothing) | atEnd -> flush p''
                                r -> r
    Decoding{} | atEnd -> flush p
    _ -> (p, Nothing)
  where
    -- an error choosing the codec is at the start of the input
    relocate e = e{errorOffset = 0, errorLine = 1, errorColumn = 1}
    newestHas (x : _) = B.elem 0x3E x
    newestHas [] = False
    -- the input starts with an XML declaration (after a byte order mark)
    declaration hd =
        let unBom b = foldr (\m r -> maybe r Just (B.stripPrefix m b)) Nothing ["\xEF\xBB\xBF", "\xFF\xFE", "\xFE\xFF"]
            b' = maybe hd id (unBom hd)
         in any (`B.isPrefixOf` b') ["<?xml", "<\0?\0x\0", "\0<\0?\0x"]

-- | Decode raw input with the codec chosen, and add it to the pending UTF-8.
push :: B.ByteString -> Parser -> (Parser, Maybe XmlError)
push raw p = case pDecoder p of
    Detecting{} -> (p, Nothing)
    Decoding codec carry off -> case decodeChunk codec off carry raw of
        Right (pieces, carry') ->
            let used = B.length carry + B.length raw - B.length carry'
             in (add pieces p{pDecoder = Decoding codec carry' (off + used)}, Nothing)
        Left (before, at, msg) -> (add [before] p, Just (errorAtEnd p before at msg))
  where
    add pieces q =
        q
            { pPending = reverse (filter (not . B.null) pieces) ++ pPending q
            , pPendingLen = pPendingLen q + sum (map B.length pieces)
            }

-- | At the end of the input: the bytes carried over must be complete.
flush :: Parser -> (Parser, Maybe XmlError)
flush p = case pDecoder p of
    Decoding codec carry off | Just (at, msg) <- flushCarry codec off carry -> (p, Just (errorAtEnd p B.empty at msg))
    _ -> (p, Nothing)

{- | An error in decoding, at input offset @at@, after all the UTF-8 decoded
so far and @before@: its line and column are those of the end of that.
-}
errorAtEnd :: Parser -> B.ByteString -> Int -> String -> XmlError
errorAtEnd p before at msg =
    let buf = B.concat (pBuf p : reverse (before : pPending p))
     in (errorIn (codecOf p) (pTrack p) buf (B.length buf) msg){errorOffset = at}

codecOf :: Parser -> Codec
codecOf p = case pDecoder p of
    Decoding c _ _ -> c
    Detecting{} -> CodecUtf8

{- | An error at offset @o@ of the buffer, which starts where the track
says.
-}
errorIn :: Codec -> Track -> B.ByteString -> Int -> String -> XmlError
errorIn codec (Track off ls col) buf o msg =
    let e = mkError buf o msg
     in XmlError
            { errorOffset = off + inputLength codec (B.take o buf)
            , errorLine = ls + errorLine e
            , errorColumn = if errorLine e == 1 then col + errorColumn e else errorColumn e
            , errorMessage = msg
            }

-- | The track after the first @i@ bytes of the buffer.
advance :: Codec -> B.ByteString -> Int -> Track -> Track
advance codec buf i (Track off ls col) = Track (off + inputLength codec r) (ls + breaks) col'
  where
    r = B.take i buf
    hasCR = B.elem 13 r
    -- a CR is a line end of its own unless an LF follows (see 'mkError')
    loneCRs
        | hasCR = length [() | j <- B.elemIndices 13 r, B.indexMaybe buf (j + 1) /= Just 10]
        | otherwise = 0
    breaks = BC.count '\n' r + loneCRs
    col'
        | breaks == 0 && not hasCR = col + countChars r
        | otherwise = case B.findIndexEnd (\w -> w == 10 || w == 13) r of
            Just j -> countChars (B.drop (j + 1) r)
            Nothing -> col + countChars r

{- | An error this far before the end of the buffer cannot be caused by the
input ending there: the grammar never looks this far ahead before failing
at an earlier offset. Nearer the end, the error might go away with more
input, and is reported once more input or the end of the input confirms
it.
-}
margin :: Int
margin = 65536

{- | How much of a chunk is appended to what was left over from the ones
before, at first (see 'feedWith').
-}
seam :: Int
seam = 1024

-- | What parsing at a position found.
data Step a
    = Done a Int Int
    | -- | the input ends before the markup does
      More
    | Bad XmlError

-- | Parse the pending input as far as it goes.
run :: (s -> Event -> s) -> s -> Bool -> Parser -> (s, Either XmlError Parser)
run f s0 atEnd p0 = loop (pPhase p0) env0 (pCount p0) 0 s0
  where
    buf = case pPending p0 of
        [] -> pBuf p0
        [x] | B.null (pBuf p0) -> x
        xs -> B.concat (pBuf p0 : reverse xs)
    len = B.length buf
    codec = codecOf p0
    track = pTrack p0
    sel = pSelect p0
    limit = expansionLimit (pOpts p0) (pReceived p0)
    env0 = (pEnv p0){envExpansionLimit = limit}

    errAt o msg = errorIn codec track buf o msg

    -- stop at @i@, before the unfinished markup or text there
    stop phase env count i acc =
        ( acc
        , Right
            p0
                { pBuf = B.drop i buf
                , pPending = []
                , pPendingLen = 0
                , pTrack = advance codec buf i track
                , pPhase = phase
                , pEnv = env
                , pCount = count
                }
        )
    failWith acc e = (acc, Left e)

    -- run a parser on the buffer from @i@
    parseAt :: Env -> Int -> Int -> FP.Parser Env PErr a -> Step a
    parseAt env count i p = case runParser p env count (BU.unsafeDrop i buf) of
        OK a count' rest -> Done a (len - B.length rest) count'
        Fail -> bad i "malformed document"
        Err (PErr pos msg) -> bad (len - pos) msg
      where
        bad o msg
            | atEnd || o + margin < len = Bad (errAt o msg)
            | otherwise = More

    events =
        noEvents
            { evStart = \s n as -> pure $! f s (EventStart n as)
            , evEnd = \s n -> pure $! f s (EventEnd n)
            , evText = \s t -> pure $! f s (EventText t)
            , evCData = \s t -> pure $! f s (EventCData t)
            , evComment = \s t -> pure $! f s (EventComment t)
            , evInstruction = \s x -> pure $! f s (EventInstruction x)
            , evSelect = \d n -> selects sel d n
            , evSubtree = \s e -> pure $! f s (EventElement e)
            }

    loop phase !env !count !i !acc = case phase of
        PProlog ->
            let p = do
                    (pro, env') <- prolog
                    local (const env') rootOpener
                    pure (pro, env')
             in case parseAt env count i p of
                    Done (pro, env') j count'
                        -- the byte after the root's @<@ must be here, to know it is one
                        | j < len || atEnd ->
                            let misc = map miscEvent (prologBefore pro ++ prologAfter pro)
                             in loop (PContent Root 0) env' count' (j - 1) (List.foldl' f (f acc (EventProlog pro)) misc)
                    Bad e -> failWith acc e
                    _ -> stop phase env count i acc
        PContent stack depth ->
            case runParser (contentLoop f atEnd sel events stack depth acc) env count (BU.unsafeDrop i buf) of
                OK (Stopped stack' depth' acc') count' rest ->
                    stop (PContent stack' depth') env count' (len - B.length rest) acc'
                OK (Closed acc') count' rest -> loop PEpilogue env count' (len - B.length rest) acc'
                OK (Failed acc' (PErr pos msg)) _ _ -> failWith acc' (errAt (len - pos) msg)
                Fail -> failWith acc (errAt i "malformed document")
                Err (PErr pos msg) -> failWith acc (errAt (len - pos) msg)
        PEpilogue ->
            let j = skipWhite i
             in if
                    | j >= len ->
                        if
                            | atEnd -> (acc, Right p0)
                            -- an LF may follow in the next chunk: the CR is
                            -- not a line end of its own
                            | j > i && BU.unsafeIndex buf (j - 1) == 0x0D -> stop phase env count (j - 1) acc
                            | otherwise -> stop phase env count j acc
                    | BU.unsafeIndex buf j /= 0x3C -> failWith acc (errAt j afterRoot)
                    | j + 1 >= len -> needMore j
                    | BU.unsafeIndex buf (j + 1) == 0x3F ->
                        step j (skipBytes 2 >> instruction) \x -> EventInstruction x
                    | j + 4 > len && not atEnd -> needMore j
                    | B.isPrefixOf "<!--" (BU.unsafeDrop j buf) ->
                        step j (skipBytes 4 >> comment) \c -> EventComment c
                    | otherwise -> failWith acc (errAt j afterRoot)
          where
            afterRoot = "unexpected content after the root element"
            needMore j = if atEnd then failWith acc (errAt j afterRoot) else stop phase env count j acc
            step j p mk = case parseAt env count j p of
                Done x k count' -> loop PEpilogue env count' k (f acc (mk x))
                Bad e -> failWith acc e
                More -> stop phase env count j acc

    skipWhite j
        | j < len, w <- BU.unsafeIndex buf j, w == 0x20 || w == 0x0A || w == 0x09 || w == 0x0D = skipWhite (j + 1)
        | otherwise = j

    miscEvent = \case
        MiscComment c -> EventComment c
        MiscInstruction x -> EventInstruction x
{-# INLINE run #-}

-- | Whether an element at this depth, with this name, is selected.
selects :: Maybe (Int -> B.ByteString -> Bool) -> Int -> B.ByteString -> Bool
selects Nothing _ _ = False
selects (Just g) d n = g d n
{-# INLINE selects #-}

-- | Where the content loop stopped.
data Stopped s
    = -- | before unfinished input, or at the end of the buffer
      Stopped Open Int s
    | -- | after the end of the root element
      Closed s
    | -- | at an error, after the events before it
      Failed s PErr

-- | A parser for the rest of the content, as far as the buffer goes.
type Content s = FP.Parser Env PErr (Stopped s)

-- | How to go on after one step of parsing (see @attempt@ in 'contentLoop').
type Attempt s a = FP.Parser Env PErr a -> (a -> Content s) -> Content s

{- | The content of the document, from the root's start tag (with no open
elements) or from where the last run stopped, as one parser over the
buffer: it stops before markup that does not end in the buffer, rewound
to its start, or before a run of text not followed by a @<@ in it.
-}
contentLoop ::
    forall s.
    (s -> Event -> s) ->
    Bool ->
    Maybe (Int -> B.ByteString -> Bool) ->
    Events (FP.Parser Env PErr) s ->
    Open ->
    Int ->
    s ->
    Content s
contentLoop f atEnd sel events stack0 depth0 s0 = loop stack0 depth0 0 s0
  where
    -- @fresh@: how many of the open elements were opened in this run; their
    -- names are slices of this buffer, copied if the run stops with them
    -- open, as they outlive it.
    --
    -- The arguments are all forced, here and below: a lazy one costs a
    -- thunk or a boxed number at every tag.
    loop :: Open -> Int -> Int -> s -> Content s
    loop !stack !depth !fresh !acc = do
        c <- peekByte
        if
            | c == 0x3C -> markup stack depth fresh acc
            | c < 0 ->
                if atEnd
                    then FP.getPos >>= \(FP.Pos here) -> pure (Failed acc (PErr here "unexpected end of input: unclosed element"))
                    else suspend stack depth fresh acc
            | otherwise -> text stack depth fresh acc

    -- stop here, before markup or text that may continue past the buffer
    suspend !stack !depth !fresh !acc = pure (Stopped (copyFresh fresh stack) depth acc)

    next Root _ _ !acc = pure (Closed acc)
    next !stack !depth !fresh !acc = loop stack depth fresh acc

    copyFresh :: Int -> Open -> Open
    copyFresh 0 st = st
    copyFresh k (Open x xs) = Open (B.copy x) (copyFresh (k - 1) xs)
    copyFresh _ Root = Root

    -- stop before the markup or text that started at @start@, with the
    -- expansion count @n0@
    rewind (FP.Pos !start) !n0 !stack !depth !fresh !acc =
        FP.setPos (FP.Pos start) >> FP.put n0 >> suspend stack depth fresh acc

    -- an error in the markup or text that started at @start@: one near the
    -- end of the buffer may be due to the input ending there
    broken (FP.Pos !start) !n0 !stack !depth !fresh !acc e@(PErr pos _)
        | not atEnd && pos <= margin = rewind (FP.Pos start) n0 stack depth fresh acc
        | otherwise = pure (Failed acc e)
    {-# NOINLINE broken #-}

    -- One step of parsing the markup or text that started at @start@, and
    -- what follows it. Going straight on, rather than returning what was
    -- found, saves building a result for every tag. If the step fails, all
    -- of that markup or text is undone: position, expansion count, events.
    attempt :: FP.Pos -> Int -> Open -> Int -> Int -> s -> Attempt s a
    attempt start@(FP.Pos here) n0 stack depth fresh acc p k =
        FP.withAnyResult
            p
            k
            (broken start n0 stack depth fresh acc (PErr here "malformed document"))
            (broken start n0 stack depth fresh acc)
    {-# INLINE attempt #-}

    -- at a @<@
    markup :: Open -> Int -> Int -> s -> Content s
    markup !stack !depth !fresh !acc = do
        start <- FP.getPos
        n0 <- FP.get
        let try :: forall a. Attempt s a
            try p k = attempt start n0 stack depth fresh acc p k
            {-# INLINE try #-}
        c1 <- peekByteAt 1
        case c1 of
            0x2F | Open top rest <- stack ->
                try (skipBytes 2 >> endTag top) \_ -> next rest (depth - 1) (max 0 (fresh - 1)) (f acc (EventEnd top))
            0x3F -> try (skipBytes 2 >> instruction) \x -> loop stack depth fresh (f acc (EventInstruction x))
            0x21 -> try markupKind \case
                MComment -> try comment \x -> loop stack depth fresh (f acc (EventComment x))
                MCData -> try cdataSection \x -> loop stack depth fresh (f acc (EventCData x))
                _ -> try (failAt "expected '<!--' or '<![CDATA['") pure
            _ -> try (skipBytes 1 >> name) \n ->
                if selects sel depth n
                    then try (elementNamed n) \e -> next stack depth fresh (f acc (EventElement e))
                    else try (startTagAttrs n) \as -> try startTagEnd \empty ->
                        if empty
                            then next stack depth fresh (f (f acc (EventStart n as)) (EventEnd n))
                            else loop (Open n stack) (depth + 1) (fresh + 1) (f acc (EventStart n as))

    -- character data and references, up to a @<@: only that shows that a run
    -- is complete, unless the input ends (all of it is parsed again if not)
    text :: Open -> Int -> Int -> s -> Content s
    text !stack !depth !fresh !acc0 = do
        start <- FP.getPos
        n0 <- FP.get
        let try :: forall a. Attempt s a
            try p k = attempt start n0 stack depth fresh acc0 p k
            {-# INLINE try #-}
            emit acc [] = acc
            emit acc [t] = f acc (EventText t)
            emit acc ts = f acc (EventText (B.concat (reverse ts)))
            go !acc chunks = try charData \t -> do
                c <- peekByte
                more acc (if B.null t then chunks else t : chunks) c
            -- after the pieces @chunks'@ (most recent first), at the byte @c@
            more !acc !chunks' !c = case c of
                0x3C -> markup stack depth fresh (emit acc chunks')
                0x26 -> try reference \case
                    RefCode code -> go acc (encodeChar code : chunks')
                    RefEntity n -> try (lookupGeneral n) \(txt, simple) ->
                        if simple
                            then try (countExpansion (B.length txt)) \_ ->
                                go acc (if B.null txt then chunks' else txt : chunks')
                            else try (withMarkup n txt (emit acc chunks')) \acc' -> go acc' []
                0x0D -> try lineEnd \lf -> go acc (encodeChar lf : chunks')
                _
                    | c < 0 ->
                        if atEnd
                            then loop stack depth fresh (emit acc chunks')
                            else rewind start n0 stack depth fresh acc0
                    | otherwise -> try (failAt "illegal character in content") pure
            -- an entity with markup in it
            withMarkup n txt acc = do
                (env', n') <- enterEntity n txt
                entityResult n (runParser (textRun events depth acc <* entityEnd) env' n' txt)
        -- most runs are one piece, up to the markup after it: no list then
        try charData \t -> do
            c <- peekByte
            if c == 0x3C && not (B.null t)
                then markup stack depth fresh (f acc0 (EventText t))
                else more acc0 (if B.null t then [] else [t]) c
{-# INLINE contentLoop #-}

--------------------------------------------------------------------------------
-- Drivers

-- | The size of the chunks 'foldHandle' reads.
chunkSize :: Int
chunkSize = 65536

{- | Fold over the events of a document read with an action that returns
the next chunk, and an empty one at the end of the input.
-}
foldChunks :: (Monad m) => Parser -> m B.ByteString -> (s -> Event -> m s) -> s -> m (Either XmlError s)
foldChunks p0 next f = go p0
  where
    go p !s = do
        chunk <- next
        if B.null chunk
            then do
                let (evs, r) = endOfInput p
                s' <- foldEvents s evs
                pure (maybe (Right s') Left r)
            else do
                let (evs, r) = feed p chunk
                s' <- foldEvents s evs
                either (pure . Left) (`go` s') r
    foldEvents !s [] = pure s
    foldEvents !s (e : es) = f s e >>= \s' -> foldEvents s' es

-- | Fold over the events of a lazy 'BL.ByteString', one chunk at a time.
foldLazy :: Parser -> (s -> Event -> s) -> s -> BL.ByteString -> Either XmlError s
foldLazy p0 f s0 input0 = go p0 s0 (BL.toChunks input0)
  where
    go p !s = \case
        [] -> case endOfInputWith f s p of
            (!s', r) -> maybe (Right s') Left r
        c : cs -> case feedWith f s p c of
            (!s', r) -> either Left (\p' -> go p' s' cs) r
{-# INLINE foldLazy #-}

-- | Fold over the events of a document read from a handle.
foldHandle :: Parser -> (s -> Event -> IO s) -> s -> Handle -> IO (Either XmlError s)
foldHandle p f s h = foldChunks p (B.hGetSome h chunkSize) f s
