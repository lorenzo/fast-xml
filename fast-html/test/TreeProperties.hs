-- | What holds for the tree of any input, and trees that are written and read back.
module TreeProperties (treePropertyTests, TagSoup (..), Page (..), contexts, properNode, textApart, stress) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (void)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (isJust)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Properties (Escaped (..), Soup (..), oneMegabyteOf)
import Text.HTML.Fast
import Text.HTML.Fast.Compact qualified as C
import Text.XML.Fast.XHTML (renderHtml)

-- | Tags that have rules of their own, and some text, at random.
newtype TagSoup = TagSoup B.ByteString
    deriving (Show)

instance Arbitrary TagSoup where
    arbitrary = TagSoup . B.concat <$> listOf piece
      where
        piece = frequency [(3, (\n -> "<" <> n <> ">") <$> elements names), (2, (\n -> "</" <> n <> ">") <$> elements names), (2, elements others)]
    shrink (TagSoup s) = [TagSoup (B.take i s <> B.drop (i + n) s) | n <- [16, 8, 4, 1], i <- [0, n .. B.length s - 1]]

names :: [B.ByteString]
names =
    ["a", "b", "i", "nobr", "font size=1", "p", "div", "address", "ul", "li", "dd", "h1", "h2", "pre", "button", "form", "x", "applet"]
        ++ ["table", "caption", "colgroup", "col", "tbody", "tr", "td", "th", "template", "select", "option", "optgroup", "input", "hr", "br"]
        ++ ["html a=b", "head", "body c=d", "frameset", "frame", "noframes", "title", "style", "script", "textarea", "noscript", "plaintext"]
        ++ ["svg", "g", "desc", "foreignObject", "math", "mi", "annotation-xml", "annotation-xml encoding=text/html", "ruby", "rt", "rtc"]

others :: [B.ByteString]
others = ["x", " ", "\n", "\0", "&amp;", "&#13;", "<!--c-->", "<?pi x>", "<!DOCTYPE html>", "<svg/>", "<input type=hidden>"]

contexts :: [Context]
contexts = map InHtml ["body", "div", "table", "tr", "td", "colgroup", "template", "select", "html", "head", "frameset", "form", "title", "script"] ++ [InSvg "svg", InSvg "desc", InMathML "mi", InMathML "annotation-xml"]

treePropertyTests :: TestTree
treePropertyTests =
    adjustOption (max (QuickCheckTests 10_000)) . testGroup "trees of any input" $
        [ testProperty "pages have a proper tree" \(TagSoup s) ->
            forAll arbitrary \scripts -> proper (parseWith (defaultParseOptions{optScripting = scripts}) s)
        , testProperty "pages have a proper tree, from pieces of tags" \(Soup s) -> proper (parse s)
        , testProperty "fragments have proper content" \(TagSoup s) ->
            forAll (elements contexts) \c -> let ns = parseFragment c s in counterexample (show ns) (all properNode ns && textApart ns)
        , testProperty "the compact tree is the same" \(TagSoup s) -> C.toDocument (C.parse s) === parse s
        , testProperty "the compact tree is the same, from pieces of tags" \(Soup s) -> C.toDocument (C.parse s) === parse s
        , testProperty "the compact tree of a fragment is the same" \(TagSoup s) ->
            forAll (elements contexts) \c -> map C.toNode (C.parseFragment c s) === parseFragment c s
        , testProperty "all ways through the compact tree lead to the same" \(TagSoup s) ->
            let e = docRoot (parse s)
                root = C.root (C.parse s)
             in conjoin
                    [ map C.toElement (C.descendants root) === descendants e
                    , C.textContent root === textContent e
                    , map C.toElement (C.childElements root) === children e
                    ]
        , testProperty "a page that is written as HTML reads the same" \(Page e) ->
            let html = renderHtml (Document (Prolog Nothing [] Nothing []) e [])
             in counterexample (show html) (docRoot (parse html) === e)
        , testProperty "text and attribute values read back, however they are escaped" \(Escaped t escaped) ->
            parseFragment (InHtml "div") ("<p a=\"" <> escaped <> "\">" <> escaped)
                === [NodeElement (Element "p" [Attribute "a" t] [NodeText t | not (B.null t)])]
        , testCase "a carriage return can come from a reference, and is white space" $ do
            let page h b = Element "html" [] [NodeElement (Element "head" [] h), NodeElement (Element "body" [] b)]
            docRoot (parse "<head>&#13;<title>x</title>") @?= page [NodeText "\r", NodeElement (Element "title" [] [NodeText "x"])] []
            docRoot (parse "<table>&#13;</table>") @?= page [] [NodeElement (Element "table" [] [NodeText "\r"])]
        , testCase "the first of equal attributes of later tags counts" $
            elementAttrs (docRoot (parse "<html a=1 b=2><body><html b=3 c=4><html c=5 a=6 d=7>")) @?= [Attribute "a" "1", Attribute "b" "2", Attribute "c" "4", Attribute "d" "7"]
        , testGroup
            "a megabyte of one thing is no trouble"
            [ testCase (show x) (both (oneMegabyteOf x))
            | x <- stress
            ]
        , testGroup
            "nor is it in many elements"
            [ testCase (show o ++ ", " ++ show x) (both (B.concat (replicate 20_000 o) <> B.take 500_000 (oneMegabyteOf x)))
            | o <- ["<div>", "<x>", "<b>", "<table>", "<svg>"]
            , x <- ["<body>", "<html>", "x<br>", "<p>x", "</y>", "<li>x</li>", "<i>x</i>", "</b>"]
            ]
        , testCase "nor are formatting elements after many markers" $
            let rep = B.concat . replicate 50_000 in both (rep "<object>" <> rep "<b>" <> rep "</b>")
        , testGroup
            "nor are many tags with different attributes"
            [ testCase (show o ++ ", " ++ show x) (both (B.concat [o <> BC.pack (show i) <> ">" | i <- [1 .. n]] <> B.concat (replicate n x)))
            | (n, (o, x)) <-
                -- here the standard itself takes quadratic time
                (1_000 :: Int, ("<b id=", "<div></b>"))
                    : map (20_000,) [("<html a", ""), ("<body a", ""), ("<b id=", ""), ("<b id=", "</i>"), ("<b id=", "<a></a>"), ("<b id=", "</b>")]
            ]
        ]

-- | Make both trees. The compact one is complete as soon as it is there.
both :: B.ByteString -> Assertion
both s = evaluate (force (parse s)) >> void (evaluate (C.parse s))

stress :: [B.ByteString]
stress =
    ["<", "x", "\0", "<b>", "</b>", "<div>", "</div>", "<p>", "</p>", "<p>x", "<li>", "<ul><li>", "<table>", "<table>x", "<table><td>"]
        ++ ["<td>", "<table><tr><td>x</table>", "<template>", "<select>", "<select><option>", "<svg>", "<svg><desc>", "<math><mi>", "<form>", "<button>"]
        ++ ["<br>", "<html a=b>", "<body a=b>", "<!--x-->", "<h1>", "<nobr>", "<a>", "<a><p>", "<b><p></b>", "<b></p>", "<x></y>", "<svg></y>", "<frameset>", "x</y>", "&amp;</y>"]

-- | What the documentation promises.
proper :: Document -> Property
proper d@(Document pro root _) = counterexample (show d) $ conjoin
    [ counterexample "declaration" (not (isJust (prologDecl pro)))
    , counterexample "root" (elementName root == "html")
    , counterexample "head" (take 1 (map elementName (children root)) == ["head"])
    , counterexample "body" (length [() | c <- children root, elementName c `elem` ["body", "frameset"]] == 1)
    , counterexample "nodes" (properNode (NodeElement root))
    ]

properNode :: Node -> Bool
properNode = \case
    NodeElement (Element n as kids) ->
        and [B.isValidUtf8 n, all (\(Attribute a v) -> B.isValidUtf8 a && B.isValidUtf8 v) as, all properNode kids, textApart kids]
    NodeText t -> not (B.null t) && B.isValidUtf8 t && B.notElem 0 t
    NodeCData _ -> False
    NodeComment t -> B.isValidUtf8 t
    NodeInstruction (Instruction t x) -> B.isValidUtf8 t && B.isValidUtf8 x

-- | No text next to other text.
textApart :: [Node] -> Bool
textApart ns = not (or (zipWith (\a b -> isText a && isText b) ns (drop 1 ns)))
  where
    isText = \case NodeText _ -> True; _ -> False

-- | A page in which everything is where HTML allows it.
newtype Page = Page Element
    deriving (Show)

instance Arbitrary Page where
    arbitrary = do
        title <- content [text]
        body <- with "body" blocks
        pure (Page (Element "html" [] [NodeElement (Element "head" [] [NodeElement (Element "title" [] title)]), body]))

-- | Nodes from these, with text in one piece.
content :: [Gen Node] -> Gen [Node]
content [] = pure []
content gens = scale (`div` 4) (joinText <$> listOf (oneof gens))
  where
    joinText = \case
        NodeText a : NodeText b : rest -> joinText (NodeText (a <> b) : rest)
        n : rest -> n : joinText rest
        [] -> []

-- | An element with content from these.
with :: B.ByteString -> [Gen Node] -> Gen Node
with n gens = do
    as <- sublistOf ["id", "class", "data-x"]
    values <- vectorOf (length as) (B.concat <$> listOf (elements ["v", " ", "&", "\"", "<", "'", "\n", "\xC3\xA9"]))
    NodeElement . Element n (zipWith Attribute as values) <$> content gens

text, comment :: Gen Node
text = NodeText <$> elements ["word", " ", "\n", "<", "&amp;", "\xC3\xA9", "</p>", "-->"]
comment = NodeComment <$> elements ["", "c", "<p>", " - "]

phrases, blocks :: [Gen Node]
phrases =
    [text, text, comment]
        ++ [with n [] | n <- ["br", "img", "input"]]
        ++ [with n phrases | n <- ["em", "b", "span", "code", "x-y", "label"]]
        ++ [with "textarea" [text], with "script" [pure (NodeText "a < b && c;\n")], with "style" [pure (NodeText "a > b {}")]]
        ++ [with "select" [with "option" [text], with "optgroup" [with "option" [text]]], with "ruby" [text, with "rt" phrases]]
        ++ [with "svg" drawing, with "math" [with "mi" [text], with "mrow" [with "mn" [text]]]]
blocks =
    phrases
        ++ [with n phrases | n <- ["p", "h2", "pre"]]
        ++ [with n blocks | n <- ["div", "section", "blockquote", "template"]]
        ++ [with "ul" [with "li" blocks], with "dl" [with "dt" phrases, with "dd" blocks], with "hr" []]
        ++ [with "table" [with "tbody" [with "tr" [with "td" blocks, with "th" phrases]]]]

drawing :: [Gen Node]
drawing = [text, comment, with "path" [], with "linearGradient" [], with "g" drawing, with "title" [text], with "foreignObject" blocks]
