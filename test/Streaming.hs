{- | Tests of what is there for huge files: 'mapFile', the SAX interface
in IO, and the folds over selected elements.
-}
module Streaming (streamingTests, withTempFile) where

import Control.Exception (ErrorCall (..), IOException, bracket, throwIO, try)
import Data.ByteString qualified as B
import Data.IORef
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openBinaryTempFile)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.File (mapFile)
import Text.XML.Fast.SAX qualified as SAX
import Text.XML.Fast.SAX.IO qualified as SAXIO

data Event
    = Start B.ByteString [Attribute]
    | End B.ByteString
    | Txt B.ByteString
    | CDat B.ByteString
    | Comm B.ByteString
    | Inst Instruction
    | Pro Prolog
    deriving (Eq, Show)

-- | The events of a document, in order, from the pure interface.
pureEvents :: B.ByteString -> Either XmlError [Event]
pureEvents = fmap reverse . SAX.fold h []
  where
    h =
        SAX.Handler
            { SAX.onStartElement = \es n as -> Start n as : es
            , SAX.onEndElement = \es n -> End n : es
            , SAX.onText = \es t -> Txt t : es
            , SAX.onCData = \es t -> CDat t : es
            , SAX.onComment = \es t -> Comm t : es
            , SAX.onInstruction = \es i -> Inst i : es
            , SAX.onProlog = \es p -> Pro p : es
            }

-- | The same from the IO interface, recorded as they happen.
ioEvents :: B.ByteString -> IO (Either XmlError [Event])
ioEvents input = do
    ref <- newIORef []
    let note e s = modifyIORef ref (e :) >> pure (s + 1)
        h =
            SAXIO.Handler
                { SAXIO.onStartElement = \s n as -> note (Start n as) s
                , SAXIO.onEndElement = \s n -> note (End n) s
                , SAXIO.onText = \s t -> note (Txt t) s
                , SAXIO.onCData = \s t -> note (CDat t) s
                , SAXIO.onComment = \s t -> note (Comm t) s
                , SAXIO.onInstruction = \s i -> note (Inst i) s
                , SAXIO.onProlog = \s p -> note (Pro p) s
                }
    r <- SAXIO.fold h (0 :: Int) input
    es <- reverse <$> readIORef ref
    pure case r of
        Right n | n == length es -> Right es
        Right n -> error ("state " ++ show n ++ " after " ++ show (length es) ++ " events")
        Left e -> Left e

fixtures :: [B.ByteString]
fixtures =
    [ "<a/>"
    , "<?xml version='1.0'?><!--c--><?p d?><a x='1' y=\"&amp;\">t<b/>u<![CDATA[v]]><!--w--><?q r?></a><!--e-->"
    , "<!DOCTYPE a [<!ENTITY e 'x<b k=\"&#65;\"/>y'><!ENTITY s 'plain'>]><a>1&e;2&s;3&e;</a>"
    , "<!DOCTYPE a [<!ATTLIST a d CDATA 'def'>]><a>\r\n<a/></a>"
    , "<!DOCTYPE r [<!ENTITY recs '<item n=\"2\"/><item n=\"3\"/>'>]><r><item n='1'/>&recs;<other><item n='4'/></other></r>"
    ]

malformed :: [B.ByteString]
malformed = ["<a>", "<a></b>", "<a><b/></a><c/>", "<!DOCTYPE a [<!ENTITY e '<b>'>]><a>&e;</a>", "\xFF\xFE<"]

-- | Items at depth 1, from the DOM.
itemsOf :: B.ByteString -> Either XmlError [Element]
itemsOf = fmap (childrenNamed "item" . docRoot) . parse

isItem :: Int -> B.ByteString -> Bool
isItem depth n = depth == 1 && n == "item"

withTempFile :: B.ByteString -> (FilePath -> IO a) -> IO a
withTempFile bytes act = do
    dir <- getTemporaryDirectory
    bracket
        (openBinaryTempFile dir "fast-xml-test.xml")
        (\(path, _) -> removeFile path)
        (\(path, h) -> B.hPut h bytes >> hClose h >> act path)

streamingTests :: TestTree
streamingTests =
    testGroup
        "huge files"
        [ testCase "the IO interface reports the same events as the pure one" do
            mapM_ (\x -> ioEvents x >>= (@?= pureEvents x)) (fixtures ++ malformed)
        , testCase "the pure interface reports the same events as before" do
            -- one document, spelled out: text merged around a simple entity
            -- and split around one with markup
            pureEvents "<!DOCTYPE a [<!ENTITY e 'x<b/>y'><!ENTITY s 'S'>]><a>1&s;2&e;3</a>"
                @?= Right
                    [ Pro (Prolog Nothing [] (Just (Doctype "a" Nothing (Just "<!ENTITY e 'x<b/>y'><!ENTITY s 'S'>"))) [])
                    , Start "a" []
                    , Txt "1S2"
                    , Txt "x"
                    , Start "b" []
                    , End "b"
                    , Txt "y"
                    , Txt "3"
                    , End "a"
                    ]
        , testCase "foldElements gives the selected elements, from entities too" do
            let doc = fixtures !! 4
            SAX.foldElements isItem (flip (:)) [] doc @?= (reverse <$> itemsOf doc)
            fmap (map (attr "n")) (SAX.foldElements isItem (flip (:)) [] doc)
                @?= Right [Just "3", Just "2", Just "1"]
        , testCase "a selected element is not searched for more" do
            SAX.foldElements (\_ n -> n == "a") (\k _ -> k + 1) (0 :: Int) "<r><a><a/></a><b><a/></b></r>"
                @?= Right 2
            -- the root is at depth 0, and can be selected
            fmap elementName (SAX.foldElements (\d _ -> d == 0) (\_ e -> Just e) Nothing "<r><x/></r>" >>= maybe (Left undefined) Right)
                @?= Right "r"
        , testCase "foldElements checks what it skips" do
            let errs = map (either (Just . errorMessage) (const Nothing))
            errs (map (SAX.foldElements isItem (\k _ -> k + 1) (0 :: Int)) malformed)
                @?= errs (map parse malformed)
        , testCase "forEachElement runs the action on each selected element" do
            let doc = fixtures !! 4
            ref <- newIORef []
            r <- SAXIO.forEachElement isItem (\e -> modifyIORef ref (e :)) doc
            r @?= Right ()
            got <- reverse <$> readIORef ref
            Right got @?= itemsOf doc
        , testCase "forEachElement may already have run when the document fails" do
            ref <- newIORef (0 :: Int)
            r <- SAXIO.forEachElement isItem (\_ -> modifyIORef ref (+ 1)) "<r><item/><item/><oops></r>"
            either (const True) (const False) r @? "the document is malformed"
            readIORef ref >>= (@?= 2)
        , testCase "an exception from an action stops the parse" do
            ref <- newIORef (0 :: Int)
            r <-
                try $
                    SAXIO.forEachElement
                        isItem
                        (\_ -> modifyIORef ref (+ 1) >> readIORef ref >>= \k -> if k == 2 then throwIO (ErrorCall "stop") else pure ())
                        "<r><item/><item/><item/></r>"
            r @?= Left (ErrorCall "stop")
            readIORef ref >>= (@?= 2)
        , testCase "mapFile gives the file's bytes" do
            let bytes = B.concat (replicate 10000 "<item n='1'>caf\xC3\xA9</item>")
            withTempFile bytes \path -> do
                m <- mapFile path
                m @?= bytes
            withTempFile "" \path -> mapFile path >>= (@?= "")
        , testCase "a mapped file parses like one read into memory" do
            let doc = fixtures !! 4
            withTempFile doc \path -> do
                m <- mapFile path
                SAX.foldElements isItem (flip (:)) [] m @?= SAX.foldElements isItem (flip (:)) [] doc
        , testCase "mapFile reports a missing file" do
            r <- try (mapFile "/nonexistent/fast-xml-test.xml")
            case r of
                Left (_ :: IOException) -> pure ()
                Right _ -> assertFailure "no exception"
        ]
