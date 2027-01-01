-- | What holds for any input, and cases that html5lib does not have.
module Properties (propertyTests, Soup (..), Escaped (..), oneMegabyteOf) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (void)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Conc (getAllocationCounter)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Text.HTML.Fast.Tokenizer
import Text.XML.Fast.Types (entityTextUtf8)
import Text.XML.Fast.XHTML (htmlEntities)

-- | Pieces of markup, stuck together at random.
newtype Soup = Soup B.ByteString
    deriving (Show)

instance Arbitrary Soup where
    arbitrary = Soup . B.concat <$> listOf (elements pieces)
    shrink (Soup s) = [Soup (B.take i s <> B.drop (i + n) s) | n <- [8, 4, 1], i <- [0, n .. B.length s - 1]]

pieces :: [B.ByteString]
pieces =
    ["<", ">", "/", "!", "?", "-", "--", "=", "'", "\"", "&", ";", "#", "x", " ", "\n", "\r", "\0", "\xFF", "\xC3\xA9"]
        ++ ["a", "B", "1", "]]>", "<!--", "-->", "<![CDATA[", "<!DOCTYPE ", "PUBLIC", "SYSTEM", "<?pi ", "&amp", "&not", "&#x41;", "&#128"]
        ++ ["<a b=c>", "</a>", "<p/>", "<script>", "</script>", "<title>", "</title>", "<style>", "</style>", "<plaintext>"]

-- | Text long enough for more than one reference, and the same with references.
data Escaped = Escaped B.ByteString B.ByteString
    deriving (Show)

instance Arbitrary Escaped where
    arbitrary = do
        parts <- scale (* 3) (listOf part)
        pure (Escaped (B.concat (map fst parts)) (B.concat (map snd parts)))
      where
        part =
            frequency
                [ (6, (\w -> (w, w)) <$> elements ["word ", "x", "; ", "#1 ", "\xC3\xA9", "\n", "a long stretch of ordinary text without any reference in it "])
                , (1, elements [("&", "&amp;"), ("<", "&lt;"), ("\"", "&quot;"), ("\xC2\xA0", "&nbsp;"), ("\xE2\x88\xB3", "&CounterClockwiseContourIntegral;")])
                , (1, elements [("&", "&#38;"), ("&", "&#x26;"), ("\xE2\x82\xAC", "&#128;"), ("\xF0\x9F\x98\x80", "&#x1F600;")])
                , (1, pure ("& ", "& "))
                ]

allModes :: [Mode]
allModes = [Markup, ForeignMarkup, PlainText] ++ [m n | m <- [EscapableText, RawText, ScriptText], n <- [Nothing, Just "title", Just "script"]]

strings :: Token -> [B.ByteString]
strings = \case
    StartTag n as _ -> n : concat [[a, v] | Attribute a v <- as]
    EndTag n -> [n]
    Text t -> [t]
    Comment t -> [t]
    Instruction t x -> [t, x]
    Doctype (DoctypeToken n p s _) -> concatMap (foldMap pure) [n, p, s]

propertyTests :: TestTree
propertyTests =
    adjustOption (max (QuickCheckTests 10_000)) . testGroup "any input" $
        [ testProperty "each token takes some of the input, in every mode" \(Soup x) ->
            let s = preprocess x
             in conjoin
                    [ maybe (property True) (\(_, rest) -> counterexample (show m) (B.length rest < B.length s && rest `B.isSuffixOf` s)) (nextToken m s)
                    | m <- allModes
                    ]
        , testProperty "text is not empty, and in one piece" \(Soup s) ->
            let ts = tokenize s
                isText = \case Text _ -> True; _ -> False
             in counterexample (show ts) (Text "" `notElem` ts && not (or (zipWith (\a b -> isText a && isText b) ts (drop 1 ts))))
        , testProperty "strings are valid UTF-8" \(Soup s) ->
            all B.isValidUtf8 (concatMap strings (tokenize s))
        , testProperty "text without markup stays as it is" \s ->
            let t = TE.encodeUtf8 (T.filter (`notElem` ("<&\r\xFEFF" :: String)) (T.pack s))
             in tokenize t === [Text t | not (B.null t)]
        , testProperty "text and attribute values read back, however they are escaped" \(Escaped t escaped) ->
            tokenize ("<title>" <> escaped <> "</title><p a=\"" <> escaped <> "\">" <> escaped)
                === [StartTag "title" [] False]
                    ++ [Text t | not (B.null t)]
                    ++ [EndTag "title", StartTag "p" [Attribute "a" t] False]
                    ++ [Text t | not (B.null t)]
        , testProperty "preprocess leaves no CR, and changes nothing more" \(Soup s) ->
            let p = preprocess s in B.notElem 0x0D p .&&. preprocess p === p
        , testCase "preprocess" $ do
            preprocess "\r\na\r\r\nb\n\rc\r" @?= "\na\n\nb\n\nc\n"
            preprocess "\xEF\xBB\xBF\xEF\xBB\xBFx" @?= "\xEF\xBB\xBFx"
        , testCase "a fragment in an element with only text has no end tag" $ do
            let only t = Just (Text t, "")
            nextToken (EscapableText Nothing) "a</textarea></><b>&amp;" @?= only "a</textarea></><b>&"
            nextToken (RawText Nothing) "</style>&amp;" @?= only "</style>&amp;"
            nextToken (ScriptText Nothing) "<!--<script></script>" @?= only "<!--<script></script>"
        , testCase "the first of many equal attributes counts" $ do
            let as = [BC.pack ('a' : show (i `mod` 50)) | i <- [0 .. 99 :: Int]]
                tag = "<p " <> B.intercalate " " [a <> "=" <> BC.pack (show i) | (i, a) <- zip [0 :: Int ..] as] <> ">"
            tokenize tag @?= [StartTag "p" [Attribute a (BC.pack (show i)) | (i, a) <- zip [0 :: Int ..] (take 50 as)] False]
        , testCase "no reference stands for more than twice its length" $
            [n | (n, x) <- M.toList htmlEntities, B.length (entityTextUtf8 x) > 2 * (B.length n + 1)] @?= []
        , testCase "elements with only text" $ do
            tokenize "<title>a&amp;<b></title><style>&amp;<b></style>"
                @?= [StartTag "title" [] False, Text "a&<b>", EndTag "title", StartTag "style" [] False, Text "&amp;<b>", EndTag "style"]
            tokenize "<script>x</SCRIPT ><b>" @?= [StartTag "script" [] False, Text "x", EndTag "script", StartTag "b" [] False]
            tokenize "<plaintext></plaintext>" @?= [StartTag "plaintext" [] False, Text "</plaintext>"]
        , testCase "processing instructions" $ do
            tokenize "<?a-1 b ?><?_ ?><?A>" @?= [Instruction "a-1" "b ", Instruction "_" "", Instruction "A" ""]
            tokenize "<?xml version='1.0'?><?a.b?>x<?a " @?= [Comment "?xml version='1.0'?", Comment "?a.b?", Text "x"]
        , testGroup
            "a megabyte of one thing is no trouble"
            [ testCase (show x) (void (evaluate (force (tokenize (oneMegabyteOf x)))))
            | x <- ["<", "&", "&lt", "</", "</>", "a</>", "<!", "<a", "<!--", "--!", "<a b", " a=b", "<a b='", "]]>", "<script><!--<script>", "<title></titl", "&a", "&#1", "<?a", "\r", "\0", "<style>\0"]
            ]
        , testCase "the first tokens of a long input come without the others" $ do
            s <- evaluate (oneMegabyteOf "<br>")
            before <- getAllocationCounter
            void (evaluate (force (take 10 (tokenize s))))
            after <- getAllocationCounter
            assertBool (show (before - after) ++ " bytes allocated") (before - after < 100_000)
        , testCase "a long name that nearly matches is no trouble" $
            void (evaluate (force (nextToken (RawText (Just (B.replicate 100_000 0x61))) (B.concat (replicate 100_000 "</b")))))
        ]

oneMegabyteOf :: B.ByteString -> B.ByteString
oneMegabyteOf x = B.concat (replicate (1_000_000 `div` B.length x) x)
