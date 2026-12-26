{- | Tests of the incremental parser ("Text.XML.Fast.Stream"): however the
input is cut into chunks, it must report what "Text.XML.Fast.SAX" reports
for the whole input.
-}
module Incremental (incrementalTests) where

import Control.Exception (ErrorCall (..), throw, try)
import Control.Monad (forM_, unless)
import Data.Bits (shiftR, xor)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), withBinaryFile)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.SAX qualified as SAX
import Text.XML.Fast.Stream

import Streaming (withTempFile)

-- | The events of the whole input, from the SAX fold.
saxEvents :: ParseOptions -> B.ByteString -> Either XmlError [Event]
saxEvents opts = fmap reverse . SAX.foldWith opts h []
  where
    h =
        SAX.Handler
            { SAX.onStartElement = \es n as -> EventStart n as : es
            , SAX.onEndElement = \es n -> EventEnd n : es
            , SAX.onText = \es t -> EventText t : es
            , SAX.onCData = \es t -> EventCData t : es
            , SAX.onComment = \es t -> EventComment t : es
            , SAX.onInstruction = \es i -> EventInstruction i : es
            , SAX.onProlog = \es p -> EventProlog p : es
            }

-- | The events of the input fed in these chunks, and the error if any.
streamEvents :: Parser -> [B.ByteString] -> ([Event], Maybe XmlError)
streamEvents = go []
  where
    go acc p [] = let (evs, r) = endOfInput p in (concat (reverse (evs : acc)), r)
    go acc p (c : cs) = case feed p c of
        (evs, Right p') -> go (evs : acc) p' cs
        (evs, Left e) -> (concat (reverse (evs : acc)), Just e)

-- | Cut the input into chunks of these sizes, cycling through them.
chunksOf :: [Int] -> B.ByteString -> [B.ByteString]
chunksOf sizes0 = go (cycle sizes0)
  where
    go (k : ks) b
        | B.null b = []
        | otherwise = B.take k b : go ks (B.drop k b)
    go [] b = [b]

-- | A deterministic pseudo-random stream (xorshift).
randoms :: Int -> [Int]
randoms seed = drop 1 (iterate next (seed * 2654435761 + 1))
  where
    next x0 =
        let x1 = x0 `xor` (x0 * 8192)
            x2 = x1 `xor` (x1 `shiftR` 7)
            x3 = x2 `xor` (x2 * 131072)
         in x3 `mod` 2147483647

-- | Ways to cut an input of @n@ bytes: whole, in single bytes (if short), at random.
splits :: Int -> Int -> [(String, [Int])]
splits seed n =
    [("whole", [max 1 n])]
        ++ [("bytes", [1]) | n <= 2048]
        ++ [("random small", map (\r -> 1 + r `mod` 7) (take 64 (randoms seed)))]
        ++ [("random", map (\r -> 1 + r `mod` 97) (take 64 (randoms (seed + 1))))]

-- | Check that every way of cutting @input@ gives what the SAX fold gives.
agrees :: String -> ParseOptions -> Int -> B.ByteString -> Assertion
agrees what opts seed input = forM_ (splits seed (B.length input)) \(how, sizes) -> do
    let expected = saxEvents opts input
        (evs, err) = streamEvents (newParser opts) (chunksOf sizes input)
        label = what ++ " (" ++ how ++ ")"
    case (expected, err) of
        (Right es, Nothing) -> unless (evs == es) (assertFailure (label ++ ": events differ"))
        (Right _, Just e) -> assertFailure (label ++ ": rejected: " ++ renderError e)
        (Left e, Nothing) -> assertFailure (label ++ ": accepted, but SAX says " ++ renderError e)
        (Left _, Just _) -> pure ()

-- | The selected elements must be those of 'SAX.foldElements'.
selectionAgrees :: String -> B.ByteString -> Assertion
selectionAgrees what input = forM_ (splits 7 (B.length input)) \(how, sizes) -> do
    let sel d _ = d == 1
        expected = reverse <$> SAX.foldElements sel (flip (:)) [] input
        (evs, err) = streamEvents (newSelectingParser defaultParseOptions sel) (chunksOf sizes input)
        got = [e | EventElement e <- evs]
    case (expected, err) of
        (Right es, Nothing) -> unless (got == es) (assertFailure (what ++ " (" ++ how ++ "): elements differ"))
        (Left _, Just _) -> pure ()
        (Right _, Just e) -> assertFailure (what ++ " (" ++ how ++ "): rejected: " ++ renderError e)
        (Left e, Nothing) -> assertFailure (what ++ " (" ++ how ++ "): accepted, but SAX says " ++ renderError e)

xmlFiles :: FilePath -> IO [FilePath]
xmlFiles dir = do
    entries <- map (dir </>) . sort <$> listDirectory dir
    subdirs <- filterMIO doesDirectoryExist entries
    here <- filterMIO doesFileExist [e | e <- entries, ".xml" `isSuffixOf` e]
    rest <- concat <$> mapM xmlFiles subdirs
    pure (sort here ++ rest)
  where
    filterMIO f = fmap concat . mapM (\x -> f x >>= \b -> pure [x | b])

-- | The same error, wherever the input is cut.
sameError :: B.ByteString -> Assertion
sameError input = do
    let Left expected = saxEvents defaultParseOptions input
    forM_ (splits 3 (B.length input)) \(how, sizes) ->
        case streamEvents (newParser defaultParseOptions) (chunksOf sizes input) of
            (_, Just e) -> assertEqual (show input ++ " (" ++ how ++ ")") expected e
            (_, Nothing) -> assertFailure (show input ++ " (" ++ how ++ "): accepted")

within :: Int -> IO a -> IO a
within secs act = timeout (secs * 1000000) act >>= maybe (assertFailure "too slow") pure

incrementalTests :: IO TestTree
incrementalTests = do
    let root = "test/xmlts/xmlconf"
    present <- doesDirectoryExist root
    files <- if present then xmlFiles root else pure []
    pure $
        testGroup
            "incremental parser"
            [ if null files
                then testCase "W3C files (skipped: run scripts/fetch-xmlts.sh)" (pure ())
                else testCase "W3C files, cut every way, give the events of the SAX fold" $
                    forM_ (zip [1 ..] files) \(k, f) -> do
                        bs <- B.readFile f
                        agrees f defaultParseOptions k bs
                        -- a cut copy must not be accepted when SAX rejects it
                        forM_ [B.length bs `div` 3, B.length bs `div` 2] \c ->
                            agrees (f ++ " cut at " ++ show c) defaultParseOptions k (B.take c bs)
            , if null files
                then testCase "W3C files, selecting (skipped)" (pure ())
                else testCase "W3C files: selected elements are those of foldElements" $
                    forM_ files \f -> B.readFile f >>= selectionAgrees f
            , testCase "documents with entities, defaults and every kind of markup" $
                forM_
                    [ "<?xml version='1.0'?><!-- c --><?pi x?><!DOCTYPE a [<!ENTITY e '<b>x</b>&amp;y'><!ATTLIST b z CDATA 'q'>]><?pi2?><a>t&e;u<![CDATA[<c>]]>&#x10000;\r\n<b/></a><!-- end --> "
                    , "<a xmlns='u' b=\"1\" c='&lt;2&gt;'>\xC3\xA9\xE2\x82\xAC\xF0\x9F\x98\x80</a>"
                    , "\xEF\xBB\xBF<a>bom</a>"
                    , "<a>" <> B.concat (replicate 200 "<b x='1'>text &amp; more</b>") <> "</a>"
                    ]
                    \doc -> agrees (show doc) defaultParseOptions 1 doc >> selectionAgrees (show doc) doc
            , testCase "UTF-16 and ISO-8859-1 input" $
                forM_
                    [ utf16 False "\xFEFF<?xml version='1.0' encoding='UTF-16'?><a b='\x20AC'>x\x1F600y</a>"
                    , utf16 True "\xFEFF<a>\x1F600\x1F600</a>"
                    , "<?xml version='1.0' encoding='ISO-8859-1'?><a>caf\xE9</a>"
                    , "<?xml version='1.0' encoding='US-ASCII'?><a>ascii</a>"
                    ]
                    \doc -> agrees (show doc) defaultParseOptions 2 doc
            , testCase "the error is the same wherever the input is cut" $
                mapM_
                    sameError
                    [ "<a>\n  <b>\n    text</c>\n</a>"
                    , "<a>\r\n<b x='1' x='2'/></a>"
                    , "<a>&undeclared;</a>"
                    , "<a>x</a>trailing"
                    , "<a>\xC3\xA9\n\xC3\xA9 <b></a>"
                    , "<a>unclosed"
                    , ""
                    , "  "
                    , "<a><!-- unterminated </a>"
                    , "<a/>\r\n\r\n<b/>"
                    , "<a/>\r\r\n <!-- c -->\r\n x"
                    ]
            , testCase "invalid encoding: offset, line and column" $ do
                let doc = "<a>\n\xC3\xA9\xC3\xA9\xFF</a>"
                forM_ (splits 5 (B.length doc)) \(how, sizes) ->
                    case streamEvents (newParser defaultParseOptions) (chunksOf sizes doc) of
                        (_, Just e) -> (errorOffset e, errorLine e, errorColumn e, how) @?= (8, 2, 3, how)
                        _ -> assertFailure "accepted"
            , testCase "an error late in a long document: offset, line and column" $ do
                let body = B.concat (replicate 5000 "<r a='1'>\xC3\xA9text</r>\n")
                    doc = "<root>\n" <> body <> "<r>\xC3\xA9</x></root>"
                    Left expected = saxEvents defaultParseOptions doc
                forM_ [[1000], [4093], [65536], [7, 13, 1]] \sizes ->
                    case streamEvents (newParser defaultParseOptions) (chunksOf sizes doc) of
                        (_, Just e) -> e @?= expected
                        _ -> assertFailure "accepted"
            , testCase "a long text node arriving in small chunks is parsed in linear time" $ do
                let doc = "<a>" <> BC.replicate 8000000 'x' <> "</a>"
                (evs, err) <- within 20 (pure $! forceEvents (streamEvents (newParser defaultParseOptions) (chunksOf [1000] doc)))
                err @?= Nothing
                -- prolog, start, text or comment, end
                evs @?= 4
            , testCase "a long comment and attribute arriving in small chunks" $ do
                let doc = "<a b='" <> BC.replicate 3000000 'v' <> "'><!--" <> BC.replicate 3000000 'c' <> "--></a>"
                (evs, err) <- within 20 (pure $! forceEvents (streamEvents (newParser defaultParseOptions) (chunksOf [512] doc)))
                err @?= Nothing
                -- prolog, start, text or comment, end
                evs @?= 4
            , testCase "the expansion limit grows with the input read" $ do
                -- 2000 bytes of expansion in a 600-byte document: within 5 per
                -- byte of the whole, not of the first chunk
                let doc = "<!DOCTYPE a [<!ENTITY e '" <> BC.replicate 100 'x' <> "'>]><a>" <> B.concat (replicate 20 "&e;") <> "</a>" <> BC.replicate 300 ' '
                    opts = defaultParseOptions{optEntityExpansionLimit = 0}
                fst (streamEvents (newParser opts) [doc]) /= [] @? "no events"
                snd (streamEvents (newParser opts) [doc]) @?= Nothing
                -- 10 times the document is too much
                let big = "<!DOCTYPE a [<!ENTITY e '" <> BC.replicate 1000 'x' <> "'>]><a>&e;&e;&e;&e;&e;&e;&e;&e;</a>"
                fmap errorMessage (snd (streamEvents (newParser opts) (chunksOf [64] big)))
                    @?= Just "entity expansion limit exceeded"
            , testCase "foldLazy and foldHandle" $ do
                let doc = "<a>" <> B.concat (replicate 1000 "<b>x</b>") <> "</a>"
                    count n (EventStart _ _) = n + 1
                    count n _ = n
                foldLazy (newParser defaultParseOptions) count (0 :: Int) (BL.fromChunks (chunksOf [100] doc)) @?= Right 1001
                r <- withTempFile doc \path ->
                    withBinaryFile path ReadMode (foldHandle (newParser defaultParseOptions) (\n e -> pure (count n e)) (0 :: Int))
                r @?= Right 1001
            , testCase "foldHandle runs the function once for each event, in order" $ do
                -- the chunks end in runs of text with markup from entities,
                -- which are then parsed again
                let run = B.concat (replicate 100 "text &m; more &amp; &#65;")
                    doc = "<!DOCTYPE r [<!ENTITY m 'x<i a=\"1\">y</i><!--c-->z'>]><r>" <> B.concat (replicate 200 (run <> "<b/>")) <> "</r>"
                    logged input = do
                        ref <- newIORef []
                        r <- withTempFile input \path ->
                            withBinaryFile path ReadMode (foldHandle (newParser defaultParseOptions) (\() e -> modifyIORef' ref (e :)) ())
                        evs <- reverse <$> readIORef ref
                        pure (evs, either Just (const Nothing) r)
                    direct input = streamEvents (newParser defaultParseOptions) (chunksOf [chunkSize] input)
                (evs, err) <- logged doc
                err @?= Nothing
                assertBool "events differ" (Right evs == saxEvents defaultParseOptions doc)
                forM_ ["<bad></r>", "text &m; &no; text</r>"] \end -> do
                    let bad = B.dropEnd 4 doc <> end
                    (evs', err') <- logged bad
                    err' @?= snd (direct bad)
                    assertBool "a parse error" (err' /= Nothing)
                    assertBool "events before the error differ" (evs' == fst (direct bad))
            , testCase "an end tag with a name longer than the margin, cut anywhere" $ do
                let nm = BC.replicate 200000 'n'
                    doc = "<r><" <> nm <> ">x</" <> nm <> "></r>"
                    Right expected = saxEvents defaultParseOptions doc
                forM_ [[100000], [200008], [200009], [65536], [300000, 7]] \sizes -> do
                    streamEvents (newParser defaultParseOptions) (chunksOf sizes doc) @?= (expected, Nothing)
                    let sel = newSelectingParser defaultParseOptions (\d _ -> d == 1)
                    snd (streamEvents sel (chunksOf sizes doc)) @?= Nothing
            , testCase "the events before an error come first, however the input is cut" $ do
                let recs k = B.concat (replicate k "<rec>data</rec>")
                    doc = "<r>" <> recs 5000 <> "<bad></r>" <> recs 20000
                    count sizes = case streamEvents (newParser defaultParseOptions) (chunksOf sizes doc) of
                        (evs, Just e) -> (length evs, errorMessage e)
                        (_, Nothing) -> (0, "accepted")
                -- prolog, start r, 5000 records, start bad
                mapM_ (\sizes -> count sizes @?= (15003, "mismatched end tag: expected </bad>, found </r>")) [[B.length doc], [1000], [65536], [200000]]
                -- an encoding error: the events of what decoded before it
                let bad = "<a>" <> recs 10000 <> "\xFF</a>"
                case streamEvents (newParser defaultParseOptions) [bad] of
                    (evs, Just e) -> (length evs, errorMessage e) @?= (30002, "invalid UTF-8 byte sequence")
                    _ -> assertFailure "accepted"
            , testCase "a piece of markup is reported as soon as it is complete" $ do
                let (_, Right p1) = feed (newParser defaultParseOptions) ("<r><rec a=\"" <> BC.replicate 8000 'x')
                    (evs, Right _) = feed p1 "\"/></r>"
                map evName evs @?= ["rec", "rec", "r"]
                -- 6 KB records in 1460-byte segments: each one as soon as its last segment is in
                let rec i = "<rec n='" <> BC.pack (show i) <> "'>" <> BC.replicate 6000 'v' <> "</rec>"
                    sel = newSelectingParser defaultParseOptions (\d _ -> d == 1)
                    feedAll p done (i : is) = do
                        let go q [] = pure q
                            go q (c : cs) = case feed q c of
                                (_, Left e) -> assertFailure (show e) >> pure q
                                (evs', Right q') -> do
                                    let got = length [() | EventElement _ <- evs']
                                    -- only the last segment of a record completes it
                                    got @?= (if null cs then 1 else 0)
                                    go q' cs
                        p' <- go p (chunksOf [1460] (rec (i :: Int)))
                        feedAll p' (done + 1) is
                    feedAll _ _ [] = pure ()
                    (_, Right p0) = feed sel "<root>"
                feedAll p0 (0 :: Int) [1 .. 50]
            , testCase "an XML declaration longer than 4096 bytes chooses the encoding" $ do
                let doc = "<?xml version=\"1.0\"" <> BC.replicate 5000 ' ' <> "encoding=\"iso-8859-1\"?><a>\xE9</a>"
                    Right expected = saxEvents defaultParseOptions doc
                forM_ [[1000], [1], [4096], [7, 4000]] \sizes ->
                    streamEvents (newParser defaultParseOptions) (chunksOf sizes doc) @?= (expected, Nothing)
            , testCase "the events before an error in text come first" $
                forM_ ["bad]]>", "x&amp;bad]]>", "bad\xEF\xBF\xBF", "bad\x01", "&no;"] \text -> do
                    let events = fst . streamEvents (newParser defaultParseOptions)
                    -- in one chunk, and far enough from its end to be reported at once
                    forM_ ["</r>", BC.replicate 100000 ' ' <> "</r>"] \end ->
                        assertEqual (show text) (events ["<r><a/>"]) (events ["<r><a/>" <> text <> end])
            , testCase "the events of an entity before an error in the same text come first" $ do
                let doc = "<!DOCTYPE r [<!ENTITY m 'x<i/>'>]><r>&m;y&no;</r>"
                    end = drop 1 . fst . streamEvents (newParser defaultParseOptions)
                forM_ [[B.length doc], [1], [40, 3]] \sizes ->
                    end (chunksOf sizes doc) @?= [EventStart "r" [], EventText "x", EventStart "i" [], EventEnd "i"]
            , testCase "the state is forced after every event" $ do
                -- the next event drops the state without looking at it
                let bad isBad doc = do
                        r <- withTempFile doc \path ->
                            withBinaryFile path ReadMode \h ->
                                try (foldHandle (newParser defaultParseOptions) (\_ e -> pure (if isBad e then throw (ErrorCall "forced") else ())) () h)
                        r @?= Left (ErrorCall "forced")
                bad (\case EventProlog _ -> True; _ -> False) "<!--c--><r/>"
                bad (== EventText "x") "<!DOCTYPE r [<!ENTITY m 'x<i/>'>]><r>&m;y</r>"
            , testCase "large chunks that end inside markup and text" $ do
                -- records of varying length, to move the ends of the chunks
                -- through the markup; some have an attribute, text and a
                -- comment longer than what is joined to a chunk's leftover
                let start = "<!DOCTYPE r [<!ENTITY s 'simple'><!ENTITY m 'x<i>y</i>z'>]>\n<r>"
                    long = BC.replicate 5000 'l'
                    oversized = "<long a='" <> long <> "'>" <> long <> "</long><!--" <> long <> "-->"
                    record i =
                        B.concat
                            [ "<rec n='" <> BC.pack (show i) <> "' e='&lt;\xC3\xA9'>\r\n"
                            , B.concat (replicate (i `mod` 37) "\xE2\x82\xAC\xF0\x9F\x98\x80")
                            , "&amp;&s;&m;<e/>"
                            , "<!-- c\xC3\xA9 --><?pi some data?><![CDATA[<&]]>\r"
                            , if i `mod` 40 == 0 then oversized else ""
                            , "</rec>\n"
                            ]
                    body = B.concat (map record [1 .. 600 :: Int])
                    doc = start <> body <> "</r>\r\n<!-- end -->\r\n"
                    sel d _ = d == 1
                    Right expected = saxEvents defaultParseOptions doc
                    Right selected = reverse <$> SAX.foldElements sel (flip (:)) [] doc
                    allSizes = [[4096], [4099], [5003], [7001, 1], [4096, 3, 2, 9000], [65536]]
                forM_ allSizes \sizes -> do
                    let label = "chunks of " ++ show sizes
                        chunks = chunksOf sizes doc
                        (evs, err) = streamEvents (newParser defaultParseOptions) chunks
                        (evs', err') = streamEvents (newSelectingParser defaultParseOptions sel) chunks
                    assertEqual label Nothing err
                    assertBool (label ++ ": events differ") (evs == expected)
                    assertEqual (label ++ ", selecting") Nothing err'
                    assertBool (label ++ ": elements differ") ([e | EventElement e <- evs'] == selected)
                -- an error after many chunks: the same offset, line and column
                forM_ ["<bad></r>", "&undeclared;</r>", "\r\r\n<x a='1' a='2'/></r>", "</r>\r\n\rtrailing"] \end -> do
                    let bad = start <> body <> end
                        Left expectedError = saxEvents defaultParseOptions bad
                    forM_ allSizes \sizes ->
                        assertEqual
                            ("chunks of " ++ show sizes ++ ", ending in " ++ show end)
                            (Just expectedError)
                            (snd (streamEvents (newParser defaultParseOptions) (chunksOf sizes bad)))
            , testCase "events come as the input arrives" $ do
                let (evs1, Right p1) = feed (newParser defaultParseOptions) "<a><b>x</b>"
                    (evs2, Right p2) = feed p1 "<c/>"
                    (evs3, Right p3) = feed p2 "</a>"
                -- prolog, start a, start b, text, end b
                length evs1 @?= 5
                length evs2 @?= 2
                evs3 @?= [EventEnd "a"]
                endOfInput p3 @?= ([], Nothing)
            ]

evName :: Event -> B.ByteString
evName = \case
    EventStart n _ -> n
    EventEnd n -> n
    _ -> ""

forceEvents :: ([Event], Maybe XmlError) -> (Int, Maybe XmlError)
forceEvents (evs, r) = let !n = length evs in (n, r)

-- | Text encoded as UTF-16.
utf16 :: Bool -> String -> B.ByteString
utf16 be = B.pack . concatMap unit . concatMap units
  where
    units c
        | fromEnum c < 0x10000 = [fromEnum c]
        | otherwise = let v = fromEnum c - 0x10000 in [0xD800 + v `div` 0x400, 0xDC00 + v `mod` 0x400]
    unit u = let hi = fromIntegral (u `div` 256); lo = fromIntegral (u `mod` 256) in if be then [hi, lo] else [lo, hi]
