module Main (main) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (minusPtr, nullPtr)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.Namespace
import Text.XML.Fast.SAX qualified as SAX

import Conformance (conformanceTests)
import Fuzz (fuzzTests)

main :: IO ()
main = do
    conf <- conformanceTests
    fuzz <- fuzzTests
    defaultMain $
        testGroup
            "fast-xml"
            [ basics
            , textTests
            , attributes
            , entities
            , dtd
            , errors
            , encodings
            , namespaces
            , sax
            , compact
            , ownership
            , regressions
            , roundTrip
            , conf
            , fuzz
            ]

-- | UTF-8 encode (OverloadedStrings ByteString literals truncate to Latin-1).
u :: String -> B.ByteString
u = TE.encodeUtf8 . T.pack

root :: B.ByteString -> Element
root s = either (error . renderError) docRoot (parse s)

kids :: B.ByteString -> [Node]
kids = elementChildren . root

failsWith :: B.ByteString -> String -> Assertion
failsWith s needle = case parse s of
    Right d -> assertFailure ("expected failure, got " ++ show d)
    Left e ->
        assertBool
            ("error " ++ show (errorMessage e) ++ " should mention " ++ show needle)
            (needle `isInfixOf` errorMessage e)

basics :: TestTree
basics =
    testGroup
        "basics"
        [ testCase "empty element" $ root "<a/>" @?= Element "a" [] []
        , testCase "nested" $
            root "<a><b>x</b><c/></a>"
                @?= Element "a" [] [NodeElement (Element "b" [] [NodeText "x"]), NodeElement (Element "c" [] [])]
        , testCase "end tag with space" $ root "<a></a  >" @?= Element "a" [] []
        , testCase "comment, PI, CDATA" $
            kids "<a><!-- c --><?t d?><![CDATA[<&]]></a>"
                @?= [NodeComment " c ", NodeInstruction (Instruction "t" "d"), NodeCData "<&"]
        , testCase "PI without data" $ kids "<a><?t?></a>" @?= [NodeInstruction (Instruction "t" "")]
        , testCase "prolog" $ do
            let Right d = parse "<?xml version=\"1.0\" encoding='UTF-8' standalone=\"yes\"?>\n<!-- hi --><?pi x?>\n<!DOCTYPE r SYSTEM \"r.dtd\"><r/><!--end-->"
                p = docProlog d
            prologDecl p @?= Just (XmlDecl "1.0" (Just "UTF-8") (Just True))
            prologBefore p @?= [MiscComment " hi ", MiscInstruction (Instruction "pi" "x")]
            prologDoctype p @?= Just (Doctype "r" (Just (SystemID "r.dtd")) Nothing)
            docEpilog d @?= [MiscComment "end"]
        , testCase "unicode names" $ root (u "<résumé ñ='1'/>") @?= Element (u "résumé") [Attribute (u "ñ") "1"] []
        , testCase "CJK names" $ root (u "<文書/>") @?= Element (u "文書") [] []
        , testCase "zero-copy text" $ do
            let input = "<a>hello</a>"
            [NodeText t] <- pure (kids input)
            t @?= "hello"
        ]

textTests :: TestTree
textTests =
    testGroup
        "character data"
        [ testCase "predefined entities" $ kids "<a>&lt;&gt;&amp;&apos;&quot;</a>" @?= [NodeText "<>&'\""]
        , testCase "char refs" $ kids "<a>&#65;&#x42;&#x20AC;&#128512;</a>" @?= [NodeText (u "AB€😀")]
        , testCase "text merges around refs" $ kids "<a>x &amp; y</a>" @?= [NodeText "x & y"]
        , testCase "'>' right after a start tag" $ do
            -- a '>' that starts the content must not be taken for the end of
            -- an empty-element tag
            let cases =
                    [ ("<a>></a>", Element "a" [] [NodeText ">"])
                    , ("<a b='1'>></a>", Element "a" [Attribute "b" "1"] [NodeText ">"])
                    , ("<a >>x</a>", Element "a" [] [NodeText ">x"])
                    , ("<r><a>></a><b/>></r>", Element "r" [] [NodeElement (Element "a" [] [NodeText ">"]), NodeElement (Element "b" [] []), NodeText ">"])
                    , ("<r><b/><c x='y'/>></r>", Element "r" [] [NodeElement (Element "b" [] []), NodeElement (Element "c" [Attribute "x" "y"] []), NodeText ">"])
                    ]
            mapM_
                ( \(doc, el) -> do
                    root doc @?= el
                    fmap C.toElement (fmap C.root (C.parse doc)) @?= Right el
                    SAX.fold SAX.defaultHandler{SAX.onText = \c t -> c <> t} "" doc @?= Right (textOf el)
                )
                cases
            "<a/ >" `failsWith` "'>' or '/>'"
            "<a /x>" `failsWith` "'>' or '/>'"
        , testCase "CRLF normalised" $ kids "<a>a\r\nb\rc\n</a>" @?= [NodeText "a\nb\nc\n"]
        , testGroup "stop bytes at every position in a word" $
            -- the scanners skip eight bytes at a time; put each special byte
            -- at every offset relative to a word boundary
            map
                ( \k -> testCase ("offset " ++ show k) do
                    let p = BC.replicate k 'x'
                        q = BC.replicate (17 - k) 'y'
                        fails doc = assertBool ("accepted " ++ show doc) (isLeft (parse doc))
                    -- text
                    elementChildren (root ("<a>" <> p <> "&amp;" <> q <> "</a>")) @?= [NodeText (p <> "&" <> q)]
                    elementChildren (root ("<a>" <> p <> "\r\n" <> q <> "</a>")) @?= [NodeText (p <> "\n" <> q)]
                    elementChildren (root ("<a>" <> p <> "]" <> q <> "</a>")) @?= [NodeText (p <> "]" <> q)]
                    fails ("<a>" <> p <> "]]>" <> q <> "</a>")
                    fails ("<a>" <> p <> "\1" <> q <> "</a>")
                    fails ("<a>" <> p <> "\xEF\xBF\xBE" <> q <> "</a>")
                    -- attribute values
                    elementAttrs (root ("<a v='" <> p <> "&amp;\t\n\"" <> q <> "'/>")) @?= [Attribute "v" (p <> "&  \"" <> q)]
                    elementAttrs (root ("<a v=\"" <> p <> "\r\n'" <> q <> "\"/>")) @?= [Attribute "v" (p <> " '" <> q)]
                    fails ("<a v='" <> p <> "<" <> q <> "'/>")
                    fails ("<a v='" <> p <> "\1" <> q <> "'/>")
                    -- comments, CDATA, processing instructions
                    elementChildren (root ("<a><!--" <> p <> "-" <> q <> "\r\n--></a>")) @?= [NodeComment (p <> "-" <> q <> "\n")]
                    fails ("<a><!--" <> p <> "--" <> q <> "--></a>")
                    elementChildren (root ("<a><![CDATA[" <> p <> "]]" <> q <> "<&]]></a>")) @?= [NodeCData (p <> "]]" <> q <> "<&")]
                    elementChildren (root ("<a><?t " <> p <> "?" <> q <> "\r?></a>")) @?= [NodeInstruction (Instruction "t" (p <> "?" <> q <> "\n"))]
                    fails ("<a><![CDATA[" <> p <> "\1" <> q <> "]]></a>")
                    fails ("<a><!--" <> p <> "\xEF\xBF\xBF" <> q <> "--></a>")
                    mapM_
                        agreesWithDom
                        [ "<a v='" <> p <> "&amp;" <> q <> "'>" <> p <> "&lt;" <> q <> "<!--" <> p <> "-" <> q <> "--><![CDATA[" <> p <> "]" <> q <> "]]></a>"
                        , "<a>" <> p <> "\r" <> q <> "<?t " <> p <> "?" <> q <> "?></a>"
                        ]
                )
                [0 .. 17]
        , testCase "CR in CDATA normalised" $ kids "<a><![CDATA[a\r\nb]]></a>" @?= [NodeCData "a\nb"]
        , testCase "] alone is fine" $ kids "<a>a]b]]c</a>" @?= [NodeText "a]b]]c"]
        , testCase "]]> rejected" $ "<a>a]]>b</a>" `failsWith` "]]>"
        , testCase "textContent" $ textContent (root "<a>x<b>y<![CDATA[z]]></b></a>") @?= "xyz"
        ]

attributes :: TestTree
attributes =
    testGroup
        "attributes"
        [ testCase "both quotes" $ elementAttrs (root "<a x=\"1\" y='2'/>") @?= [Attribute "x" "1", Attribute "y" "2"]
        , testCase "spaces around =" $ elementAttrs (root "<a x = \"1\"/>") @?= [Attribute "x" "1"]
        , testCase "normalisation" $ elementAttrs (root "<a x=\"a\tb\nc\r\nd\"/>") @?= [Attribute "x" "a b c d"]
        , testCase "char ref whitespace kept" $ elementAttrs (root "<a x=\"a&#10;b&#9;\"/>") @?= [Attribute "x" "a\nb\t"]
        , testCase "refs" $ elementAttrs (root "<a x=\"&lt;&amp;&quot;'\"/>") @?= [Attribute "x" "<&\"'"]
        , testCase "duplicate" $ "<a x='1' x='2'/>" `failsWith` "duplicate attribute"
        , testCase "duplicate among many" $
            "<a a='1' b='1' c='1' d='1' e='1' f='1' g='1' h='1' i='1' j='1' k='1' l='1' m='1' a='2'/>" `failsWith` "duplicate"
        , testCase "< rejected" $ "<a x='<'/>" `failsWith` "'<'"
        , testCase "missing space" $ "<a x='1'y='2'/>" `failsWith` "whitespace"
        , testCase "attr lookup" $ attr "y" (root "<a x='1' y='2'/>") @?= Just "2"
        ]

entities :: TestTree
entities =
    testGroup
        "entities"
        [ testCase "internal text entity" $
            kids "<!DOCTYPE a [<!ENTITY e 'hello'>]><a>&e; world</a>" @?= [NodeText "hello world"]
        , testCase "entity with markup" $
            kids "<!DOCTYPE a [<!ENTITY e '<b>x</b>y'>]><a>1&e;2</a>"
                @?= [NodeText "1", NodeElement (Element "b" [] [NodeText "x"]), NodeText "y2"]
        , testCase "nested entities" $
            kids "<!DOCTYPE a [<!ENTITY x 'X'><!ENTITY y '[&x;&x;]'>]><a>&y;</a>" @?= [NodeText "[XX]"]
        , testCase "entity in attribute" $
            elementAttrs (root "<!DOCTYPE a [<!ENTITY x 'a&#9;b'><!ENTITY y '&x;!'>]><a v='&y;'/>")
                @?= [Attribute "v" "a b!"]
        , testCase "char ref in entity value expanded at declaration" $
            kids "<!DOCTYPE a [<!ENTITY e '&#60;b/>'>]><a>&e;</a>" @?= [NodeElement (Element "b" [] [])]
        , testCase "double-escaped amp (XML spec 4.6)" $
            kids "<!DOCTYPE a [<!ENTITY amp2 '&#38;#38;'>]><a>&amp2;</a>" @?= [NodeText "&"]
        , testCase "first declaration wins" $
            kids "<!DOCTYPE a [<!ENTITY e '1'><!ENTITY e '2'>]><a>&e;</a>" @?= [NodeText "1"]
        , testCase "parameter entity expands declarations" $
            kids "<!DOCTYPE a [<!ENTITY % d '<!ENTITY e \"pe\">'>%d;]><a>&e;</a>" @?= [NodeText "pe"]
        , testCase "undeclared" $ "<a>&nope;</a>" `failsWith` "undeclared entity"
        , testCase "recursive" $ "<!DOCTYPE a [<!ENTITY x '&y;'><!ENTITY y '&x;'>]><a>&x;</a>" `failsWith` "recursive"
        , testCase "unbalanced markup in entity" $ "<!DOCTYPE a [<!ENTITY e '<b>'>]><a>&e;</b></a>" `failsWith` "entity"
        , testCase "external entity not loaded" $
            "<!DOCTYPE a [<!ENTITY e SYSTEM 'file:///etc/passwd'>]><a>&e;</a>" `failsWith` "external entity"
        , testCase "billion laughs" $ billionLaughs `failsWith` "expansion limit"
        , testCase "expansion limit configurable" $ do
            let doc = "<!DOCTYPE a [<!ENTITY e '0123456789'>]><a>&e;&e;&e;</a>"
            assertBool "should fail" (isLeft (parseWith defaultParseOptions{optEntityExpansionLimit = 25} doc))
            assertBool "should pass" (not (isLeft (parseWith defaultParseOptions{optEntityExpansionLimit = 30} doc)))
        , testCase "doctype processing can be disabled" $
            assertBool
                "undeclared"
                ( isLeft
                    ( parseWith
                        defaultParseOptions{optProcessDoctype = False}
                        "<!DOCTYPE a [<!ENTITY e 'x'>]><a>&e;</a>"
                    )
                )
        ]

billionLaughs :: B.ByteString
billionLaughs =
    BC.unlines $
        ["<!DOCTYPE lolz [", "<!ENTITY lol \"lol\">"]
            ++ [ BC.pack ("<!ENTITY lol" ++ show i ++ " \"" ++ concat (replicate 10 ("&lol" ++ prev i ++ ";")) ++ "\">")
               | i <- [1 .. 9 :: Int]
               ]
            ++ ["]>", "<lolz>&lol9;</lolz>"]
  where
    prev 1 = ""
    prev i = show (i - 1)

dtd :: TestTree
dtd =
    testGroup
        "DTD"
        [ testCase "default attributes" $
            elementAttrs (root "<!DOCTYPE a [<!ATTLIST a x CDATA 'dx' y CDATA #IMPLIED z CDATA #FIXED 'fz'>]><a x='given'/>")
                @?= [Attribute "x" "given", Attribute "z" "fz"]
        , testCase "non-CDATA normalisation" $
            elementAttrs (root "<!DOCTYPE a [<!ATTLIST a t NMTOKENS #IMPLIED>]><a t='  a   b  '/>")
                @?= [Attribute "t" "a b"]
        , testCase "full internal subset" $ do
            let doc =
                    B.concat
                        [ "<!DOCTYPE doc [\n"
                        , "<!ELEMENT doc (head, (p | list)*, foot?)>\n"
                        , "<!ELEMENT p (#PCDATA | em)*>\n"
                        , "<!ELEMENT em (#PCDATA)>\n"
                        , "<!ELEMENT br EMPTY>\n<!ELEMENT any ANY>\n"
                        , "<!ATTLIST doc id ID #REQUIRED kind (a|b|c) 'a' n NOTATION (gif) #IMPLIED>\n"
                        , "<!NOTATION gif PUBLIC '-//GIF//EN'>\n"
                        , "<!NOTATION png SYSTEM 'png'>\n"
                        , "<!ENTITY logo SYSTEM 'logo.gif' NDATA gif>\n"
                        , "<?pi in dtd?><!-- comment in dtd -->\n"
                        , "]>\n<doc id='x'/>"
                        ]
            elementAttrs (root doc) @?= [Attribute "id" "x", Attribute "kind" "a"]
            case prologDoctype . docProlog <$> parse doc of
                Right (Just dt) -> assertBool "subset kept" (maybe False ("NOTATION gif" `B.isInfixOf`) (doctypeInternalSubset dt))
                Right Nothing -> assertFailure "no doctype"
                Left e -> assertFailure (renderError e)
        , testCase "bad content model" $ "<!DOCTYPE a [<!ELEMENT a (b|c,d)>]><a/>" `failsWith` "separator"
        , testCase "PE ref inside declaration" $ "<!DOCTYPE a [<!ENTITY % p 'x'><!ENTITY e '%p;'>]><a/>" `failsWith` "parameter entity"
        ]

errors :: TestTree
errors =
    testGroup
        "errors"
        [ testCase "mismatched tag" $ "<a></b>" `failsWith` "mismatched end tag"
        , testCase "mismatched prefix" $ "<abc></ab>" `failsWith` "mismatched"
        , testCase "unclosed" $ "<a><b></b>" `failsWith` "unclosed"
        , testCase "no root" $ "<!-- x -->" `failsWith` "root"
        , testCase "two roots" $ "<a/><b/>" `failsWith` "after the root"
        , testCase "text after root" $ "<a/>x" `failsWith` "after the root"
        , testCase "double hyphen in comment" $ "<a><!-- a -- b --></a>" `failsWith` "'--'"
        , testCase "late XML decl" $ " <?xml version='1.0'?><a/>" `failsWith` "XML declaration"
        , testCase "bad version" $ "<?xml version='2.0'?><a/>" `failsWith` "version"
        , testCase "control char" $ "<a>\1</a>" `failsWith` "illegal character"
        , testCase "illegal char ref" $ "<a>&#0;</a>" `failsWith` "illegal character"
        , testCase "U+FFFE" $ "<a>\xEF\xBF\xBE</a>" `failsWith` "U+FFFE"
        , testCase "invalid UTF-8" $ "<a>\xC3\x28</a>" `failsWith` "UTF-8"
        , testCase "bad name start" $ "<1a/>" `failsWith` "name"
        , testCase "line and column" $ case parse "<a>\n  <b>\n</a>" of
            Left e -> (errorLine e, errorColumn e) @?= (3, 3)
            Right _ -> assertFailure "should fail"
        , testCase "unterminated comment" $ "<a><!-- x" `failsWith` "unterminated comment"
        ]

encodings :: TestTree
encodings =
    testGroup
        "encodings"
        [ testCase "UTF-8 BOM" $ root "\xEF\xBB\xBF<a/>" @?= Element "a" [] []
        , testCase "UTF-16LE" $ root (utf16le "\xFEFF<a>é</a>") @?= Element "a" [] [NodeText (u "é")]
        , testCase "UTF-16BE" $ root (utf16be "\xFEFF<a>€</a>") @?= Element "a" [] [NodeText (u "€")]
        , testCase "UTF-16 without BOM" $ do
            root (utf16le "<?xml version='1.0'?><a>x</a>") @?= Element "a" [] [NodeText "x"]
            root (utf16be "<?xml version='1.0'?><a>x</a>") @?= Element "a" [] [NodeText "x"]
        , testCase "UTF-16 surrogate pairs" $
            root (utf16le "\xFEFF<a>\x1F600\x10FFFF\x10000</a>") @?= Element "a" [] [NodeText (u "\x1F600\x10FFFF\x10000")]
        , testCase "UTF-16 errors" $ do
            let at bytes off msg = case parse (B.pack bytes) of
                    Left e -> do
                        errorOffset e @?= off
                        assertBool (errorMessage e) (msg `isInfixOf` errorMessage e)
                    Right _ -> assertFailure "accepted invalid UTF-16"
                start = [0xFF, 0xFE, 0x3C, 0, 0x61, 0, 0x3E, 0]
                end = [0x3C, 0, 0x2F, 0, 0x61, 0, 0x3E, 0]
            at (start ++ [0x00, 0xD8] ++ end) 8 "unpaired surrogate" -- high, then not low
            at (start ++ [0x00, 0xDC] ++ end) 8 "unpaired surrogate" -- low alone
            at (start ++ [0x00, 0xD8]) 8 "unpaired surrogate" -- high at the end
            at (start ++ [0x00, 0xD8, 0x00, 0xD8] ++ end) 8 "unpaired surrogate" -- two highs
            at (start ++ [0x41]) 8 "odd number of bytes"
            at ([0xFE, 0xFF, 0, 0x3C, 0, 0x61, 0, 0x3E, 0xD8, 0x00, 0, 0x78] ++ [0, 0x3C]) 8 "unpaired surrogate" -- big-endian
        , testProperty "UTF-16 agrees with UTF-8" $ \(TextChars cs) ->
            let doc = "<a>" ++ cs ++ "</a>"
                expected = either (Left . renderError) Right (parse (u doc))
                via enc = either (Left . renderError) Right (parse (enc ('\xFEFF' : doc)))
             in fmap docRoot (via utf16le) === fmap docRoot expected
                    .&&. fmap docRoot (via utf16be) === fmap docRoot expected
        , testCase "ISO-8859-1" $ root "<?xml version='1.0' encoding='ISO-8859-1'?><a>\xE9</a>" @?= Element "a" [] [NodeText (u "é")]
        , testCase "unsupported" $ "<?xml version='1.0' encoding='EBCDIC'?><a/>" `failsWith` "unsupported encoding"
        ]
  where
    utf16le = TE.encodeUtf16LE . T.pack
    utf16be = TE.encodeUtf16BE . T.pack

-- | Character data drawn from all UTF-8 / UTF-16 widths.
newtype TextChars = TextChars String deriving (Show)

instance Arbitrary TextChars where
    arbitrary = TextChars <$> listOf (elements "ab \n\x7F\x80\xE9\x7FF\x800\x20AC\xD7FF\xE000\xFFFD\x10000\x1F600\x10FFFF")

namespaces :: TestTree
namespaces =
    testGroup
        "namespaces"
        [ testCase "resolution" $ do
            let Right e = resolveElement (root "<a xmlns='urn:d' xmlns:p='urn:p'><p:b p:x='1' y='2'/><c/></a>")
            neName e @?= QName (Just "urn:d") "a" Nothing
            let [NNodeElement b, NNodeElement c] = neChildren e
            neName b @?= QName (Just "urn:p") "b" (Just "p")
            neAttrs b @?= [NAttribute (QName (Just "urn:p") "x" Nothing) "1", NAttribute (QName Nothing "y" Nothing) "2"]
            neName c @?= QName (Just "urn:d") "c" Nothing
        , testCase "undeclare default" $ do
            let Right e = resolveElement (root "<a xmlns='urn:d'><b xmlns=''/></a>")
                [NNodeElement b] = neChildren e
            qnNamespace (neName b) @?= Nothing
        , testCase "xml prefix" $
            fmap (map naName . neAttrs) (resolveElement (root "<a xml:lang='en'/>"))
                @?= Right [QName (Just xmlNamespace) "lang" Nothing]
        , testCase "undeclared prefix" $ assertBool "fails" (isLeft (resolveElement (root "<p:a/>")))
        , testCase "duplicate expanded attribute" $
            assertBool "fails" (isLeft (resolveElement (root "<a xmlns:p='u' xmlns:q='u' p:x='1' q:x='2'/>")))
        ]

sax :: TestTree
sax =
    testGroup
        "SAX"
        [ testCase "count elements" $
            SAX.fold SAX.defaultHandler{SAX.onStartElement = \n _ _ -> n + 1} (0 :: Int) "<a><b/><c><d/></c></a>" @?= Right 4
        , testCase "events" $ do
            let h =
                    SAX.defaultHandler
                        { SAX.onStartElement = \s n as -> s ++ ["<" ++ BC.unpack n ++ concatMap (\(Attribute k v) -> " " ++ BC.unpack k ++ "=" ++ BC.unpack v) as]
                        , SAX.onEndElement = \s n -> s ++ ["/" ++ BC.unpack n]
                        , SAX.onText = \s t -> s ++ [show t]
                        , SAX.onCData = \s t -> s ++ ["cdata " ++ show t]
                        , SAX.onComment = \s t -> s ++ ["comment " ++ show t]
                        }
            SAX.fold h [] "<!--x--><a k='v'>t&amp;u<b/><![CDATA[c]]></a>"
                @?= Right ["comment \"x\"", "<a k=v", "\"t&u\"", "<b", "/b", "cdata \"c\"", "/a"]
        , testCase "errors agree with DOM" $
            fmap (const ()) (SAX.fold SAX.defaultHandler () "<a><b></a>") @?= fmap (const ()) (parse "<a><b></a>")
        ]

-- | Both DOMs accept the document and build the same tree.
sameAsDom :: B.ByteString -> Assertion
sameAsDom bs = case (parse bs, C.parse bs) of
    (Right d, Right c) -> C.toDocument c @?= d
    (a, b) -> assertFailure ("expected both to accept\nDOM: " ++ show a ++ "\ncompact: " ++ show (fmap C.toDocument b))

{- | Both DOMs build the same tree, or both reject the document with the
same error. For lists that mix valid and invalid documents.
-}
agreesWithDom :: B.ByteString -> Assertion
agreesWithDom bs = case (parse bs, C.parse bs) of
    (Right d, Right c) -> C.toDocument c @?= d
    (Left e, Left e') -> e' @?= e
    (a, b) -> assertFailure ("DOM: " ++ show a ++ "\ncompact: " ++ show (fmap C.toDocument b))

-- | Both DOMs reject the document with the same error.
sameErrorAsDom :: B.ByteString -> Assertion
sameErrorAsDom bs = case (parse bs, C.parse bs) of
    (Left e, Left e') -> e' @?= e
    (a, b) -> assertFailure ("expected both to reject\nDOM: " ++ show a ++ "\ncompact: " ++ show (fmap C.toDocument b))

compact :: TestTree
compact =
    testGroup
        "compact DOM"
        [ testGroup
            "representation and navigation"
            [ testCase "predefined literals" $ do
                let Right d = C.parse "<!DOCTYPE a [<!ENTITY ampx 'A'>]><a>&ampx;&amp;&#233;</a>"
                C.textContent (C.root d) @?= u "A&\233"
            , testCase "basic" $ sameAsDom "<?xml version='1.0'?><!--c--><a x='1' y=\"&lt;\"><b>t&amp;u</b><![CDATA[x]]><?p d?><!--k--><c/></a><!--e-->"
            , testCase "accessors" $ do
                let Right d = C.parse "<r><i k='v'>one</i><i>two</i><j/>tail</r>"
                    r = C.root d
                C.name r @?= "r"
                map C.name (C.childElements r) @?= ["i", "i", "j"]
                map C.textContent (C.childrenNamed "i" r) @?= ["one", "two"]
                fmap (C.attr "k") (C.child "i" r) @?= Just (Just "v")
                C.textContent r @?= "onetwotail"
                length (C.descendants r) @?= 3
                map C.kind (C.children r) @?= [C.ElementNode, C.ElementNode, C.ElementNode, C.TextNode]
            , testCase "patterns take nodes apart like the conversion to the DOM" $ do
                let docs =
                        [ "<a x='1' y='&amp;'>t&#233;<b/><!--c--><?p d?><![CDATA[x]]><b>u\r\n<c/></b>v</a>"
                        , "<!DOCTYPE a [<!ENTITY e '<b k=\"v\"/>t<c/>'>]><a>x&e;&amp;<d/>&e;</a>"
                        , "<a/>"
                        ]
                    -- total without a wildcard: checks the COMPLETE pragmas
                    viaPatterns :: C.Node -> Node
                    viaPatterns = \case
                        C.Element n as cs -> NodeElement (Element n as (map viaPatterns cs))
                        C.Text t -> NodeText t
                        C.CData t -> NodeCData t
                        C.Comment t -> NodeComment t
                        C.Instruction t c -> NodeInstruction (Instruction t c)
                    elementNames :: C.Node -> [B.ByteString]
                    elementNames = \case
                        C.Elem n _ es -> n : concatMap elementNames es
                        C.Text _ -> []
                        C.CData _ -> []
                        C.Comment _ -> []
                        C.Instruction _ _ -> []
                mapM_
                    ( \doc -> do
                        let Right d = C.parse doc
                            r = C.root d
                        viaPatterns r @?= C.toNode r
                        elementNames r @?= map C.name (filter C.isElement (r : C.descendants r))
                    )
                    docs
            , testCase "the patterns example in the module docs" $ do
                let prices :: C.Node -> [B.ByteString]
                    prices (C.Elem "book" _ es) = [t | C.Element "price" _ [C.Text t] <- es]
                    prices _ = []
                    Right d = C.parse "<shop><book>\n <title>A</title>\n <price>10</price>\n</book><book><price>2&#48;</price></book></shop>"
                concatMap prices (C.childElements (C.root d)) @?= ["10", "20"]
            , testCase "childElements is children without the other nodes" $ do
                let docs =
                        [ "<a>t<b/><!--c--><?p d?><![CDATA[x]]><b>u<c/></b>v</a>"
                        , "<!DOCTYPE a [<!ENTITY e '<b/>t<c/>'>]><a>x&e;&amp;<d/>&e;</a>"
                        , "<a>only text &amp; refs</a>"
                        , "<a/>"
                        ]
                    everywhere f nd = f nd : concatMap (everywhere f) (C.children nd)
                mapM_
                    ( \doc -> do
                        let Right d = C.parse doc
                            names f = map (map C.name) (everywhere f (C.root d))
                        names C.childElements @?= names (filter C.isElement . C.children)
                    )
                    docs
            , testCase "raw text accessors" $ do
                let Right d = C.parse "<!DOCTYPE r [<!ENTITY t 'T'>]><r>a&amp;b&t;\r\nc<i>&#65;</i></r>"
                    r = C.root d
                map C.kind (C.children r) @?= [C.TextNode, C.ElementNode]
                map C.text (C.children r) @?= ["a&bT\nc", ""]
                C.textContent r @?= "a&bT\ncA"
            , testCase "very deep nesting does not recurse" $ do
                let n = 200000
                    Right d = C.parse (B.concat (replicate n "<d k='v'>") <> "x" <> B.concat (replicate n "</d>"))
                    depth nd = case C.childElements nd of
                        [c] -> 1 + depth c
                        _ -> 1 :: Int
                depth (C.root d) @?= n
            ]
        , testGroup
            "deferred text"
            [ testCase "CRLF text" $ sameAsDom "<a>x\r\ny\rz</a>"
            , testCase "references next to text and markup" $
                sameAsDom "<a>&amp;&lt;x&#233;&#x1F600;&gt;<b/>&quot;&apos;\r\n<c>&#10;</c></a>"
            , agreementCases "references and line ends" $
                [ "<a>x&amp;y&#233;&#x1F600;&lt;&gt;&quot;&apos;z</a>"
                , "<a>line\r\nnext\rlast\r</a>"
                , "<a>\r\n</a>"
                , "<a>&amp;</a>"
                , "<!DOCTYPE a [<!ENTITY e ''><!ENTITY t 'T'>]><a>&e;&e;</a>"
                , "<!DOCTYPE a [<!ENTITY e ''><!ENTITY t 'T'>]><a>&e;x&e;<b/>&e;&t;&e;</a>"
                , "<!DOCTYPE a SYSTEM 'x.dtd'><a>&u;x&u;</a>"
                , "<!DOCTYPE a SYSTEM 'x.dtd'><a>&u;</a>"
                , "<!DOCTYPE a [<!ENTITY m 'q<b/>r'>]><a>x&amp;y&m;z&#65;</a>"
                , "<!DOCTYPE a [<!ENTITY m 'q<b/>r'>]><a>x\r\ny&m;&m;</a>"
                , "<!DOCTYPE a [<!ENTITY m '<b/>'><!ENTITY e ''>]><a>&e;&m;&e;</a>"
                , "<a>x&undeclared;</a>"
                , "<a>x&#0;</a>"
                , "<a>x&amp</a>"
                , "<a>]]&gt;</a>"
                , "<a>x]]>y</a>"
                , "<a>&#x10FFFF;&#9;&#1234;&#x41;x\r\n\r\r&lt;&#65536;&#xFFFD;&#xa9;&#xA9;</a>"
                , "<a>\r</a>"
                , "<a>a\rb\r\nc&amp;\r</a>"
                , "<a>&#38;#38;</a>"
                , "<!DOCTYPE a [<!ENTITY t 'T'><!ENTITY e ''>]><a>a&amp;&t;&#65;&e;\r\nb&t;</a>"
                , "<!DOCTYPE a [<!ENTITY amp '&#38;#38;'><!ENTITY lt '&#38;#60;'>]><a>&amp;&lt;</a>"
                ]
            , testCase "expansion limit applies to unexpanded references" $ do
                let doc = "<!DOCTYPE a [<!ENTITY t '0123456789'>]><a>&t;&t;&t;</a>"
                assertBool "should fail" (isLeft (C.parseWith defaultParseOptions{optEntityExpansionLimit = 25} doc))
                assertBool "should pass" (not (isLeft (C.parseWith defaultParseOptions{optEntityExpansionLimit = 30} doc)))
            ]
        , testGroup
            "entity expansion"
            [ testCase "entities with markup merge text" $
                sameAsDom "<!DOCTYPE a [<!ENTITY e 'x<b>y</b>z'><!ENTITY t 'T'>]><a>1&e;2&t;3</a>"
            , testCase "entity that is only text" $
                -- character references are expanded when the entity is declared: '&#38;#60;'
                -- becomes '&#60;', which expands to a '<' that is text
                sameAsDom "<!DOCTYPE a [<!ENTITY e '&#38;#60;&#62;x'>]><a>1&e;2<b/>&e;</a>"
            , testCase "entity names starting like predefined ones" $
                sameAsDom "<!DOCTYPE a [<!ENTITY ampx 'A'><!ENTITY ltx 'L'><!ENTITY quo 'Q'>]><a>&ampx;&ltx;&quo;&amp;</a>"
            , testCase "predefined references stay escaped in entity values" $
                sameAsDom "<!DOCTYPE a [<!ENTITY e 'x&lt;b/>&#38;amp;y'>]><a>&e;</a>"
            , testCase "many adjacent expansions merge into one text node" $
                sameAsDom (B.concat ("<!DOCTYPE a [<!ENTITY e 'x<!--c-->y'><!ENTITY s 'S'>]><a>t" : replicate 500 "&s;&#233;&amp;" ++ ["&e;u</a>"]))
            , agreementCases "elements in entity text" $
                [ "<!DOCTYPE a [<!ENTITY e '<b x=\"1\" y=\"2\"><c/>t</b>'>]><a>&e;<d>&e;</d></a>"
                , "<!DOCTYPE a [<!ENTITY e '<b x=\"1\" x=\"2\"/>'>]><a>&e;</a>"
                , "<!DOCTYPE a [<!ENTITY e '<b>'>]><a>&e;</b></a>"
                , "<!DOCTYPE a [<!ENTITY e '</a>'>]><a>&e;</a>"
                , "<!DOCTYPE a [<!ENTITY e '<b><c></c>'>]><a>&e;</b></a>"
                , "<!DOCTYPE a [<!ENTITY f '<c>&#38;amp;</c>'><!ENTITY e '<b>&f;&f;</b>'>]><a>&e;</a>"
                ]
            , testCase "rejected the same way" $ do
                -- the x of a hexadecimal reference must be lower case
                sameErrorAsDom "<a>&#X41;</a>"
                -- a bare '&' in the replacement text of a nested entity
                sameErrorAsDom "<!DOCTYPE a [<!ENTITY f '<c>&#38;</c>'><!ENTITY e '<b>&f;&f;</b>'>]><a>&e;</a>"
            ]
        , testGroup
            "attributes"
            [ testCase "decoded attributes and DTD defaults" $
                sameAsDom "<!DOCTYPE a [<!ATTLIST a d CDATA 'dv' t NMTOKENS #IMPLIED>]><a v='a&#10;b' t=' x  y '/>"
            , agreementCases "duplicates and spacing" $
                [ "<r" <> numberedAttrs 12 <> "><e" <> numberedAttrs 30 <> "/></r>"
                , "<r" <> numberedAttrs 12 <> " a3='x'/>"
                , "<r" <> numberedAttrs 30 <> " a17='x' a2='y'/>"
                , "<r b='1' c='2' b='3' c='4'/>"
                , "<r><e x='1'/><e x='1' y='&amp;' z='&#233;'>t</e></r>"
                , "<r x='1'y='2'/>"
                , "<r x='1' y='2'"
                , "<r x='1' / >"
                ]
            ]
        , testGroup
            "end tags and errors"
            [ agreementCases "nesting and end tags" $
                [ "<a><b><c></c><d/></b><e></e></a>"
                , "<a><b></c></a>"
                , "<a><b></a>"
                , "<a><b>"
                , "<a></a ><b/>"
                , "<r><ab></a></r>"
                , "<r><a></ab></r>"
                , "<r><a></a"
                , "<r><a></"
                , "<r><a></a\t\n></r>"
                , "<r><a></a/></r>"
                , "<r><\195\169l>x</\195\169l></r>"
                , "<r><\195\169l></\195\169></r>"
                , B.concat (replicate 2000 "<d>") <> B.concat (replicate 2000 "</d>")
                ]
            , testGroup "errors agree" [testCase (show d) (sameErrorAsDom d) | d <- ["<a></b>", "<a>&x;</a>", "<a x='1' x='2'/>", "<a>"]]
            ]
        , testCase "Text accessors" $ do
            let check input = do
                    let Right d = C.parse input
                        r = C.root d
                        nodes = r : concatMap (\n -> n : C.children n) (C.children r)
                    map C.textT nodes @?= map (TE.decodeUtf8 . C.text) nodes
                    map C.textContentT nodes @?= map (TE.decodeUtf8 . C.textContent) nodes
                    T.unpack (C.textContentT r) @?= T.unpack (TE.decodeUtf8 (C.textContent r))
                doc = "<!DOCTYPE r [<!ENTITY t '\195\169'>]><r>a&amp;b&t;\r\nc<i>&#x1F600;\226\130\172</i>tail<![CDATA[x]]><!--k--><?p d?></r>"
            -- a GHC-allocated buffer: the Text shares it
            check (B.copy doc)
            -- a buffer outside the GHC heap: the Text is a copy
            check
                =<< BU.unsafePackMallocCStringLen
                =<< BU.unsafeUseAsCStringLen
                    doc
                    ( \(p, n) -> do
                        q <- mallocBytes n
                        copyBytes q p n
                        pure (q, n)
                    )
            let Right d = C.parse (B.copy doc)
            C.textContentT (C.root d) @?= T.pack "a&b\233\nc\128512\8364tailx"
        ]

-- | Copies of a DOM that do not keep the input alive.
ownership :: TestTree
ownership =
    testGroup
        "DOM ownership"
        [ testCase "copyElement" $ do
            let inputs =
                    [ "<a/>"
                    , "<a x='1'/>"
                    , "<a>t</a>"
                    , "<!DOCTYPE r [<!ENTITY e 'E'>]><r xmlns:p='u' p:k='v' j=''><p:i>a&amp;b&e;</p:i><![CDATA[c]]><!--m--><?pi d?><e/>\r\nt</r>"
                    ]
            mapM_
                ( \i -> do
                    let input = B.copy i
                        Right doc = parse input
                        e = docRoot doc
                        e' = copyElement e
                    e' @?= e
                    assertBool ("shares the input: " ++ show i) (all (not . inside input) (strings e'))
                )
                inputs
        , testProperty "copyElement equals the original" $ \(Doc e) -> copyElement e === e
        ]

-- | Attributes a1='1' .. ak='k'.
numberedAttrs :: Int -> B.ByteString
numberedAttrs k = B.concat [B.concat [" a", BC.pack (show j), "='", BC.pack (show j), "'"] | j <- [1 .. k]]

{- | One test per document, named after it: the two DOMs agree on each
(same tree, or same error).
-}
agreementCases :: String -> [B.ByteString] -> TestTree
agreementCases label docs = testGroup label [testCase (caseName k d) (agreesWithDom d) | (k, d) <- zip [1 :: Int ..] docs]
  where
    -- numbered, so that two long documents cut to the same prefix differ
    caseName k d = let n = show d in show k ++ ". " ++ (if length n > 70 then take 66 n ++ "...\"" else n)

--------------------------------------------------------------------------------
-- Round trip

newtype Doc = Doc Element deriving (Show)

instance Arbitrary Doc where
    arbitrary = Doc <$> sized genElement
    shrink (Doc e) = Doc <$> shrinkElement e

genName :: Gen B.ByteString
genName = do
    s <- elements (["a", "b", "x", "ns:el", "_u", "é", "名"] :: [String])
    rest <- listOf (elements "abc-.1")
    pure (TE.encodeUtf8 (T.pack (s ++ take 4 rest)))

genText :: Gen B.ByteString
genText =
    TE.encodeUtf8 . T.pack
        <$> listOf1
            ( frequency
                [(10, elements "abc xyz"), (2, elements "<>&\"'\n\t"), (1, elements "é€😀]")]
            )

genElement :: Int -> Gen Element
genElement n = do
    nm <- genName
    names <- nubBy' <$> listOf genName
    vals <- vectorOf (length names) (oneof [pure "", genText])
    k <- if n <= 1 then pure 0 else choose (0, 4)
    cs <- vectorOf k (genNode (n `div` 2))
    pure (Element nm (zipWith Attribute names vals) (mergeText cs))
  where
    nubBy' = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

genNode :: Int -> Gen Node
genNode n =
    frequency
        [ (4, NodeElement <$> genElement n)
        , (4, NodeText <$> genText)
        , -- "]]>" inside CDATA renders as two sections, so leave it out
          (1, NodeCData . noCdEnd <$> genText)
        , (1, NodeComment . B.filter (/= 0x2D) <$> genText)
        , (1, NodeInstruction . Instruction "pi" . B.filter (\w -> w /= 0x3F && w /= 0x0D) . dropSp <$> genText)
        ]
  where
    dropSp = BC.dropWhile (`elem` (" \t\n" :: String))

mergeText :: [Node] -> [Node]
mergeText (NodeText a : NodeText b : r) = mergeText (NodeText (a <> b) : r)
mergeText (x : r) = x : mergeText r
mergeText [] = []

shrinkElement :: Element -> [Element]
shrinkElement (Element n as cs) =
    [Element n as' cs | as' <- shrinkList (const []) as]
        ++ [Element n as (mergeText cs') | cs' <- shrinkList (const []) cs]
        ++ [e | NodeElement e <- cs]

roundTrip :: TestTree
roundTrip =
    testGroup
        "round trip"
        [ testProperty "parse . render == id" $ \(Doc e) ->
            let d = Document (Prolog Nothing [] Nothing []) e []
             in parse (render d) === Right d
        , testProperty "compact DOM equals DOM" $ \(Doc e) ->
            let bs = renderElement e
             in fmap C.toDocument (C.parse bs) === parse bs
        , testProperty "SAX sees the same elements as DOM" $ \(Doc e) ->
            let bs = renderElement e
                count el = 1 + sum (map count (children el))
             in SAX.fold SAX.defaultHandler{SAX.onStartElement = \c _ _ -> c + 1} (0 :: Int) bs === Right (count e)
        ]

-- | Remove every "]]>" (repeatedly, so none is left).
noCdEnd :: B.ByteString -> B.ByteString
noCdEnd t = case B.breakSubstring "]]>" t of
    (a, r)
        | B.null r -> a
        | otherwise -> noCdEnd (a <> B.drop 3 r)

-- | Every string of an element.
strings :: Element -> [B.ByteString]
strings (Element n as cs) = n : concatMap (\(Attribute a v) -> [a, v]) as ++ concatMap node cs
  where
    node = \case
        NodeElement e -> strings e
        NodeText t -> [t]
        NodeCData t -> [t]
        NodeComment t -> [t]
        NodeInstruction (Instruction a b) -> [a, b]

-- | Whether a non-empty string points into a buffer.
inside :: B.ByteString -> B.ByteString -> Bool
inside buf s = not (B.null s) && p >= b && p < b + B.length buf
  where
    addr (BI.BS fp _) = unsafeForeignPtrToPtr fp `minusPtr` nullPtr
    p = addr s
    b = addr buf

-- | All character data of an element, in document order.
textOf :: Element -> B.ByteString
textOf e = B.concat [t | n <- elementChildren e, t <- case n of NodeText x -> [x]; NodeElement c -> [textOf c]; _ -> []]

--------------------------------------------------------------------------------
-- Regressions

-- | Bugs found in review, one test each.
regressions :: TestTree
regressions =
    testGroup
        "regressions"
        [ testCase "a parameter entity that refers to itself is rejected, not a crash" $ do
            "<!DOCTYPE a [<!ENTITY % p '&#37;p;'> %p;]><a/>" `failsWith` "recursive reference to entity '%p'"
            "<!DOCTYPE a [<!ENTITY % p '&#37;q;'><!ENTITY % q '&#37;p;'> %p;]><a/>" `failsWith` "recursive reference"
        , testCase "nested parameter entities still work" $
            kids "<!DOCTYPE a [<!ENTITY % q \"<!ENTITY e 'E'>\"><!ENTITY % p '&#37;q;'> %p;]><a>&e;</a>" @?= [NodeText "E"]
        , testCase "the depth limit applies to parameter entities" $ do
            let doc = "<!DOCTYPE a [<!ENTITY % q \"<!ENTITY e 'E'>\"><!ENTITY % p '&#37;q;'> %p;]><a>&e;</a>"
            assertBool "depth 1" (isLeft (parseWith defaultParseOptions{optEntityDepthLimit = 1} doc))
            assertBool "depth 2" (not (isLeft (parseWith defaultParseOptions{optEntityDepthLimit = 2} doc)))
        , testCase "the depth limit applies to entities without markup" $ do
            let doc = "<!DOCTYPE a [<!ENTITY x '&y;'><!ENTITY y 'hello'>]><a>&x;</a>"
                opts k = defaultParseOptions{optEntityDepthLimit = k}
            assertBool "DOM, depth 1" (isLeft (parseWith (opts 1) doc))
            assertBool "compact, depth 1" (isLeft (C.parseWith (opts 1) doc))
            assertBool "SAX, depth 1" (isLeft (SAX.foldWith (opts 1) SAX.defaultHandler () doc))
            fmap (elementChildren . docRoot) (parseWith (opts 2) doc) @?= Right [NodeText "hello"]
        , testCase "a processing instruction starting with 'xml' is not the XML declaration" $ do
            kids "<?xml-stylesheet encoding=\"some-format\"?><a>x</a>" @?= [NodeText "x"]
            kids "<?xml-stylesheet type='text/xsl' href='s.xsl'?><a>x</a>" @?= [NodeText "x"]
            "<?xml version='1.0' encoding='some-format'?><a/>" `failsWith` "unsupported encoding"
            -- the encoding is found however much whitespace comes before it
            kids (B.concat ["<?xml version='1.0'", BC.replicate 600 ' ', "encoding='ISO-8859-1'?><a>\233</a>"]) @?= [NodeText (u "\233")]
        , testCase "name parts after a colon must start like a name" $ do
            let resolves doc = either (const False) (not . isLeft . resolve) (parse doc)
            assertBool "p:1foo" (not (resolves "<p:1foo xmlns:p='urn:x'/>"))
            assertBool "xmlns:1foo" (not (resolves "<a xmlns:1foo='urn:x'/>"))
            assertBool "p:a1 is fine" (resolves "<p:a1 xmlns:p='urn:x'/>")
            assertBool "p:\233 is fine" (resolves (u "<p:\233 xmlns:p='urn:x'/>"))
        , testCase "namespace checks see processing instructions in the internal subset" $ do
            fmap (fmap (const ()) . resolve) (parse "<!DOCTYPE a [<?p:t x?>]><a/>")
                @?= Right (Left "colon in processing instruction target: p:t")
        , testCase "attribute-list definitions need whitespace between them" $ do
            "<!DOCTYPE a [<!ATTLIST a x CDATA '1'y CDATA '2'>]><a/>" `failsWith` "expected whitespace"
            fmap (elementAttrs . docRoot) (parse "<!DOCTYPE a [<!ATTLIST a x CDATA '1' y CDATA '2' >]><a/>")
                @?= Right [Attribute "x" "1", Attribute "y" "2"]
        , testCase "a CR from a character reference survives in CDATA, comments and PIs" $ do
            kids "<!DOCTYPE a [<!ENTITY e '<![CDATA[x&#13;y]]>'>]><a>&e;</a>" @?= [NodeCData "x\ry"]
            kids "<!DOCTYPE a [<!ENTITY e '<!--x&#13;y-->'>]><a>&e;</a>" @?= [NodeComment "x\ry"]
            kids "<!DOCTYPE a [<!ENTITY e '<?p x&#13;y?>'>]><a>&e;</a>" @?= [NodeInstruction (Instruction "p" "x\ry")]
            sameAsDom "<!DOCTYPE a [<!ENTITY e '<![CDATA[x&#13;y]]><!--&#13;-->'>]><a>&e;</a>"
        , testCase "a PUBLIC doctype with an empty system literal renders and parses back" $ do
            let Right d = parse "<!DOCTYPE a PUBLIC 'example' ''><a/>"
            parse (render d) @?= Right d
        , testCase "error lines count CR line ends" $ do
            let errorLineOf doc = either (Just . errorLine) (const Nothing) (parse doc)
            errorLineOf "<a>\r</b>" @?= Just 2
            errorLineOf "<a>\r\n</b>" @?= Just 2
            errorLineOf "<a>\r\r\n\n</b>" @?= Just 4
        , testCase "the first attribute repeated later is reported, however many there are" $ do
            let doc k = B.concat ["<r a='1' b='1'", numberedAttrs k, " b='2' a='2'/>"]
            mapM_
                ( \k -> do
                    doc k `failsWith` "duplicate attribute 'a'"
                    sameErrorAsDom (doc k)
                )
                [0, 8, 9, 20]
        , testCase "an empty entity makes no SAX text event" $ do
            let events = SAX.fold SAX.defaultHandler{SAX.onText = \c t -> c ++ [t]} []
            events "<!DOCTYPE a [<!ENTITY e ''>]><a>&e;</a>" @?= Right []
            events "<!DOCTYPE a [<!ENTITY e ''>]><a>x&e;y</a>" @?= Right ["xy"]
            events "<!DOCTYPE a SYSTEM 'x.dtd'><a>&u;</a>" @?= Right []
        , testCase "']]>' from an entity is rejected like ']]>' in the document" $ do
            let doc = "<!DOCTYPE a [<!ENTITY e 'x]]>y'>]><a>&e;</a>"
            doc `failsWith` "']]>' is not allowed"
            sameErrorAsDom doc
            assertBool "SAX" (isLeft (SAX.fold SAX.defaultHandler () doc))
            -- an attribute value may contain it
            fmap (elementAttrs . docRoot) (parse "<!DOCTYPE a [<!ENTITY e 'x]]>y'>]><a v='&e;'/>")
                @?= Right [Attribute "v" "x]]>y"]
        , testCase "a general and a parameter entity may share a name" $ do
            let doc = "<!DOCTYPE a [<!ENTITY x '&amp;'><!ENTITY % x \"<!ATTLIST a v CDATA '&x;'>\"> %x;]><a/>"
            fmap (elementAttrs . docRoot) (parse doc) @?= Right [Attribute "v" "&"]
            sameAsDom doc
        , testCase "a CR from a reference in an entity value declared by a parameter entity stays" $ do
            let doc = "<!DOCTYPE a [<!ENTITY % p \"<!ENTITY e 'x&#13;y'>\"> %p;]><a>&e;</a>"
            kids doc @?= [NodeText "x\ry"]
            sameAsDom doc
        , testCase "a document declared US-ASCII must be ASCII" $ do
            "<?xml version='1.0' encoding='US-ASCII'?><a>\195\169</a>" `failsWith` "non-ASCII"
            "\xEF\xBB\xBF<?xml version='1.0' encoding='ascii'?><a>\195\169</a>" `failsWith` "non-ASCII"
            kids "<?xml version='1.0' encoding='US-ASCII'?><a>x</a>" @?= [NodeText "x"]
        , testCase "the byte order of UTF-16 must agree with the declared encoding" $ do
            let le = B.concatMap (\w -> B.pack [w, 0])
                be = B.concatMap (\w -> B.pack [0, w])
                decl enc = "<?xml version='1.0' encoding='" <> enc <> "'?><a/>"
            ("\xFF\xFE" <> le (decl "UTF-16BE")) `failsWith` "contradicts"
            ("\xFE\xFF" <> be (decl "UTF-16LE")) `failsWith` "contradicts"
            le (decl "UTF-8") `failsWith` "contradicts"
            be (decl "UTF-16LE") `failsWith` "contradicts"
            mapM_
                (\d -> assertBool (show d) (not (isLeft (parse d))))
                [ "\xFF\xFE" <> le (decl "UTF-16")
                , "\xFF\xFE" <> le (decl "UTF-16LE")
                , "\xFE\xFF" <> be (decl "UTF-16BE")
                , le (decl "UTF-16LE")
                , be (decl "UTF-16")
                ]
        , testCase "encoding errors report their line and column" $ do
            let position doc = either (\e -> Just (errorOffset e, errorLine e, errorColumn e)) (const Nothing) (parse doc)
            position "<a>\n\xFF</a>" @?= Just (4, 2, 1)
            position "\xEF\xBB\xBF<a>\nx\xFF</a>" @?= Just (8, 2, 2)
            -- UTF-16LE "<a>\nx" then an unpaired surrogate
            position ("\xFF\xFE" <> B.concatMap (\w -> B.pack [w, 0]) "<a>\nx" <> "\x00\xDC") @?= Just (12, 2, 2)
            assertEqual "compact" (position "<a>\n\xFF</a>") (either (\e -> Just (errorOffset e, errorLine e, errorColumn e)) (const Nothing) (C.parse "<a>\n\xFF</a>"))
        , testCase "notation names used in NDATA and NOTATION types have no colon" $ do
            let resolves doc = either (const False) (not . isLeft . resolve) (parse doc)
            assertBool "NDATA" (not (resolves "<!DOCTYPE a [<!ENTITY i SYSTEM 'i.bin' NDATA p:f>]><a/>"))
            assertBool "NOTATION type" (not (resolves "<!DOCTYPE a [<!ATTLIST a n NOTATION (f|p:g) #IMPLIED>]><a/>"))
            assertBool "no colon is fine" (resolves "<!DOCTYPE a [<!NOTATION f SYSTEM 'f'><!ENTITY i SYSTEM 'i.bin' NDATA f><!ATTLIST a n NOTATION (f) #IMPLIED>]><a/>")
        , testCase "a CR in a comment from a reference reads back as LF after rendering" $ do
            -- documented in Text.XML.Fast.Render: comments have no escapes
            let Right d = parse "<!DOCTYPE a [<!ENTITY e '<!--x&#13;y-->'>]><a>&e;</a>"
            fmap (elementChildren . docRoot) (parse (render d)) @?= Right [NodeComment "x\ny"]
        , testCase "the three ways of decoding predefined entities agree" $ do
            -- matched byte by byte in the lexer and in the compact DOM's fast
            -- decoder, and by name in its fallback decoder
            let predefinedRefs = "&amp;&lt;&gt;&quot;&apos;"
                saxText doc = B.concat <$> SAX.fold SAX.defaultHandler{SAX.onText = \c t -> c ++ [t]} [] doc
                check doc expected = do
                    fmap (textContent . docRoot) (parse doc) @?= Right expected
                    fmap (C.textContent . C.root) (C.parse doc) @?= Right expected
                    saxText doc @?= Right expected
            -- no declarations: the fast decoder
            check ("<a>x" <> predefinedRefs <> "y</a>") "x&<>\"'y"
            -- names close to the predefined ones: the fallback decoder
            check
                ( "<!DOCTYPE a [<!ENTITY ampx 'A'><!ENTITY quo 'Q'><!ENTITY apo 'P'><!ENTITY gtx 'G'><!ENTITY l 'L'>]><a>x"
                    <> predefinedRefs
                    <> "&ampx;&quo;&apo;&gtx;&l;y</a>"
                )
                "x&<>\"'AQPGLy"
        ]
