{- | The tokenizer tests of html5lib. Get them with
@scripts/fetch-html5lib-tests.sh@; without them, this is skipped.
-}
module Html5lib (html5libTests) where

import Data.Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as B
import Data.Char (chr)
import Data.List (sort, sortOn)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (readHex)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty
import Test.Tasty.HUnit

import Text.HTML.Fast.Tokenizer

data Case = Case
    { description :: String
    , input :: T.Text
    , output :: [Token]
    , modes :: [Mode]
    }

html5libTests :: IO TestTree
html5libTests = do
    let dir = "test/html5lib-tests/tokenizer"
    there <- doesDirectoryExist dir
    files <- if there then sort . filter ((== ".test") . takeExtension) <$> listDirectory dir else pure []
    testGroup "html5lib tokenizer tests" <$> mapM (file dir) files
  where
    file dir f = do
        r <- eitherDecodeFileStrict (dir </> f)
        pure $ testGroup f case r >>= parseEither cases of
            Left e -> [testCase "can be read" (assertFailure e)]
            Right cs -> [testCase (show k ++ ": " ++ description c) (check c) | (k, c) <- zip [1 :: Int ..] cs]
    cases = withObject "file" \o -> do
        -- the tests for output as XML are in a file of their own, for another API
        ts <- o .:? "tests" .!= []
        mapM testOf ts

check :: Case -> Assertion
check c = mapM_ run (modes c)
  where
    run m = assertEqual (show m ++ ", " ++ show (input c)) (map sorted (output c)) (map sorted (tokens m text))
    text = preprocess (bom <> TE.encodeUtf8 (input c))
    -- 'preprocess' removes one, which belongs to the encoding and not to the text
    bom = "\xEF\xBB\xBF"
    -- the order of attributes is not in the tests, where they are an object
    sorted = \case
        StartTag n as c -> StartTag n (sortOn attrName as) c
        t -> t

{- | The tokens in this mode, and after an end tag as markup. Unlike
'tokenize', a start tag does not change the mode.
-}
tokens :: Mode -> B.ByteString -> [Token]
tokens mode s = case nextToken mode s of
    Nothing -> []
    Just (t, rest) -> t : tokens (case t of EndTag _ -> Markup; _ -> mode) rest

testOf :: Value -> Parser Case
testOf = withObject "test" \o -> do
    escaped <- o .:? "doubleEscaped" .!= False
    let unescape = if escaped then unescapeUnicode else id
    lastTag <- o .:? "lastStartTag"
    states <- o .:? "initialStates" .!= ["Data state"]
    -- a CDATA section is part of the markup here, so it needs its start
    let cdata = states == ["CDATA section state" :: T.Text]
    Case
        <$> o .: "description"
        <*> ((if cdata then ("<![CDATA[" <>) else id) . unescape <$> o .: "input")
        <*> (joinText <$> (mapM (tokenOf unescape) =<< o .: "output"))
        <*> mapM (modeOf (TE.encodeUtf8 <$> lastTag)) states
  where
    modeOf n = \case
        "Data state" -> pure Markup
        "RCDATA state" -> pure (EscapableText n)
        "RAWTEXT state" -> pure (RawText n)
        "Script data state" -> pure (ScriptText n)
        "PLAINTEXT state" -> pure PlainText
        "CDATA section state" -> pure ForeignMarkup
        s -> fail ("unknown state " ++ show s)

tokenOf :: (T.Text -> T.Text) -> Value -> Parser Token
tokenOf unescape v =
    parseJSON v >>= \case
        String "Character" : [t] -> Text <$> string t
        String "Comment" : [t] -> Comment <$> string t
        [String "ProcessingInstruction", t, x] -> Instruction <$> string t <*> string x
        String "EndTag" : n : _ -> EndTag <$> string n
        String "StartTag" : n : as : closing -> do
            attrs <- parseJSON as
            StartTag
                <$> string n
                <*> pure [Attribute (bytes a) (bytes x) | (a, x) <- M.toList (attrs :: M.Map T.Text T.Text)]
                <*> case closing of [] -> pure False; c : _ -> parseJSON c
        String "DOCTYPE" : [n, p, s, correct] ->
            fmap Doctype $
                DoctypeToken <$> optional n <*> optional p <*> optional s <*> (not <$> parseJSON correct)
        x -> fail ("unknown token " ++ show x)
  where
    bytes = TE.encodeUtf8 . unescape
    string = fmap bytes . parseJSON
    optional = fmap (fmap bytes) . parseJSON

joinText :: [Token] -> [Token]
joinText = \case
    Text a : Text b : rest -> joinText (Text (a <> b) : rest)
    t : rest -> t : joinText rest
    [] -> []

-- | Decode @\\uXXXX@; half a surrogate pair becomes U+FFFD, as in UTF-8.
unescapeUnicode :: T.Text -> T.Text
unescapeUnicode t = case T.breakOn "\\u" t of
    (a, b)
        | T.null b -> a
        | (hex, rest) <- T.splitAt 4 (T.drop 2 b)
        , T.length hex == 4
        , [(c, "")] <- readHex (T.unpack hex) ->
            a <> T.singleton (chr c) <> unescapeUnicode rest
        | otherwise -> a <> "\\u" <> unescapeUnicode (T.drop 2 b)
