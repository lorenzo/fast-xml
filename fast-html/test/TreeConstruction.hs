{- | The tree construction tests of the web platform tests. Get them with
@scripts/fetch-tests.sh@; without them, this is skipped.
-}
module TreeConstruction (treeConstructionTests) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.List (isPrefixOf, sort)
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty
import Test.Tasty.HUnit

import Text.HTML.Fast
import Text.HTML.Fast.Compact qualified as C

-- | The sections of a test, by the name after the @#@.
type Case = [(B.ByteString, B.ByteString)]

treeConstructionTests :: IO TestTree
treeConstructionTests = do
    let dir = "test/wpt/html/syntax/parsing/resources"
    there <- doesDirectoryExist dir
    files <- if there then sort . filter isTest <$> listDirectory dir else pure []
    testGroup "web platform tests for tree construction" <$> mapM (file dir) files
  where
    -- those others have scripts that change the page
    isTest f = takeExtension f == ".dat" && not ("scripted_" `isPrefixOf` f)
    file dir f = do
        cases <- casesOf <$> B.readFile (dir </> f)
        pure (testGroup f [testCase (show k ++ ": " ++ BC.unpack (B.take 60 (section "data" c))) (check c) | (k, c) <- zip [1 :: Int ..] cases])

section :: B.ByteString -> Case -> B.ByteString
section n = fromMaybe "" . lookup n

casesOf :: B.ByteString -> [Case]
casesOf = filter (not . ofTheDom) . splitCases . filter ((/= "description") . fst) . sections . BC.lines
  where
    sections ls = case dropWhile (not . isHeader) ls of
        [] -> []
        h : rest ->
            let (body, rest') = break isHeader rest
             in (B.drop 1 h, B.intercalate "\n" body) : sections rest'
    isHeader l = l `elem` ["#data", "#errors", "#new-errors", "#document", "#document-fragment", "#script-on", "#script-off", "#description"]
    -- there, a browser shows a copy of the chosen option
    ofTheDom = B.isInfixOf "<selectedcontent>" . section "data"
    splitCases = \case
        [] -> []
        s : rest -> let (c, rest') = break ((== "data") . fst) rest in (s : c) : splitCases rest'

check :: Case -> Assertion
check c = mapM_ run scripting
  where
    scripting = case (lookup "script-on" c, lookup "script-off" c) of
        (Just _, _) -> [True]
        (_, Just _) -> [False]
        _ -> [False, True]
    input = section "data" c
    run s = assertEqual (show s ++ ", " ++ show input) (trim (section "document" c)) (trim (actual (defaultParseOptions{optScripting = s})))
        >> assertEqual "the compact tree" (ordinary (defaultParseOptions{optScripting = s})) (fromCompact (defaultParseOptions{optScripting = s}))
    ordinary opts = maybe (Left (parseWith opts input)) (\x -> Right (parseFragmentWith opts x input)) fragment
    fromCompact opts = maybe (Left (C.toDocument (C.parseWith opts input))) (\x -> Right (map C.toNode (C.parseFragmentWith opts x input))) fragment
    fragment =
        lookup "document-fragment" c >>= \ctx -> Just case BC.words ctx of
            ["svg", n] -> InSvg n
            ["math", n] -> InMathML n
            _ -> InHtml (BC.strip ctx)
    actual opts = case ordinary opts of
        Left d -> dumpDocument d
        Right ns -> dump (maybe top around fragment) 0 ns
    around = \case
        InHtml _ -> top
        InSvg n -> Parent Svg n []
        InMathML n -> Parent MathML n []
    trim = BC.dropWhileEnd (== '\n')

-- | The vocabulary that an element belongs to, which follows from where it is.
data Vocabulary = Html | Svg | MathML
    deriving (Eq)

-- | Where a node is: in this vocabulary, right inside an element of it with this name.
data Parent = Parent Vocabulary B.ByteString [Attribute]

vocabularyIn :: Parent -> Element -> Vocabulary
vocabularyIn (Parent v parent as) (Element n attrs _) = case v of
    Html -> inHtml
    Svg
        | parent `elem` ["foreignObject", "desc", "title"] -> inHtml
        | neverForeign -> Html
        | otherwise -> Svg
    MathML
        | parent `elem` ["mi", "mo", "mn", "ms", "mtext"] -> if n `elem` ["mglyph", "malignmark"] then MathML else inHtml
        | parent == "annotation-xml" && any isHtml as -> inHtml
        | parent == "annotation-xml" && n == "svg" -> Svg
        | neverForeign -> Html
        | otherwise -> MathML
  where
    inHtml = case n of "svg" -> Svg; "math" -> MathML; _ -> Html
    isHtml (Attribute a x) = a == "encoding" && BC.map lower x `elem` ["text/html", "application/xhtml+xml"]
    lower ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch
    -- next to SVG or MathML only at the top of a fragment (there are more, but not in the tests)
    neverForeign = n `elem` ["br", "div", "h1", "nobr", "p"] || n == "font" && any ((== "color") . attrName) attrs

top :: Parent
top = Parent Html "" []

dumpDocument :: Document -> B.ByteString
dumpDocument (Document pro root epi) =
    B.concat
        [ dump top 0 (map misc (prologBefore pro))
        , foldMap doctype (prologDoctype pro)
        , dump top 0 (map misc (prologAfter pro) ++ [NodeElement root] ++ map misc epi)
        ]
  where
    misc = \case
        MiscComment t -> NodeComment t
        MiscInstruction i -> NodeInstruction i
    doctype (Doctype n ext _) = "| <!DOCTYPE " <> n <> external ext <> ">\n"
    external = \case
        Nothing -> ""
        Just (SystemID s) -> ids "" s
        Just (PublicID p s) -> ids p s
    ids p s
        | B.null p && B.null s = ""
        | otherwise = " \"" <> p <> "\" \"" <> s <> "\""

-- | In the format of the tests.
dump :: Parent -> Int -> [Node] -> B.ByteString
dump parent depth = foldMap \case
    NodeText t -> line ("\"" <> t <> "\"")
    NodeCData t -> line ("CDATA " <> t)
    NodeComment t -> line ("<!-- " <> t <> " -->")
    NodeInstruction (Instruction t x) -> line ("<?" <> t <> " " <> x <> "?>")
    NodeElement e@(Element n as kids) ->
        let v = vocabularyIn parent e
            inner = dump (Parent v n as)
            attributes = foldMap (at (depth + 1)) (sort [attribute v a <> "=\"" <> x <> "\"" | Attribute a x <- as])
         in line ("<" <> designator v <> n <> ">")
                <> attributes
                <> if v == Html && n == "template"
                    then at (depth + 1) "content" <> inner (depth + 2) kids
                    else inner (depth + 1) kids
  where
    line = at depth
    at d t = "| " <> BC.replicate (2 * d) ' ' <> t <> "\n"
    designator = \case
        Html -> ""
        Svg -> "svg "
        MathML -> "math "
    attribute v a
        | v == Html = a
        | a == "xmlns" = "xmlns xmlns"
        | a `elem` namespaced = BC.map (\ch -> if ch == ':' then ' ' else ch) a
        | otherwise = a
    namespaced = ["xlink:actuate", "xlink:arcrole", "xlink:href", "xlink:role", "xlink:show", "xlink:title", "xlink:type", "xml:lang", "xml:space", "xmlns:xlink"]
