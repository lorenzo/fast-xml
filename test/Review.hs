{- | Regression tests for the findings of the final review: inputs that
took quadratic time or memory, and documents handled wrongly.

The timing tests use sizes at which the quadratic versions took from
several seconds to minutes; the linear ones take milliseconds, so the
time limits leave a wide margin.
-}
module Review (reviewTests) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isSuffixOf)
import System.Mem (getAllocationCounter)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.Namespace (resolve, resolveWith)
import Text.XML.Fast.SAX qualified as SAX

-- | Run an action, failing if it takes more than this many seconds.
within :: Int -> IO a -> IO a
within secs act =
    timeout (secs * 1000000) act >>= maybe (assertFailure ("took more than " ++ show secs ++ " s")) pure

-- | The error message of each front end, or Nothing if it accepts.
messages :: B.ByteString -> [Maybe String]
messages doc =
    [ either (Just . errorMessage) (const Nothing) (parse doc)
    , either (Just . errorMessage) (const Nothing) (C.parse doc)
    , either (Just . errorMessage) (const Nothing) (SAX.fold SAX.defaultHandler () doc)
    ]

nums :: Int -> [String]
nums k = map show [0 .. k - 1]

reviewTests :: TestTree
reviewTests =
    testGroup
        "final review"
        [ testGroup
            "linear time"
            [ testCase "compact DOM: many entities and many text nodes" $ within 10 do
                let doc =
                        B.concat
                            [ "<!DOCTYPE r ["
                            , BC.pack (concat ["<!ENTITY e" ++ i ++ " \"x\">" | i <- nums 40000])
                            , "<!ENTITY m \"&e0;\">]><r>"
                            , B.concat (replicate 40000 "<b>&e1;&m;</b>")
                            , "</r>"
                            ]
                fmap C.toDocument (C.parse doc) @?= parse doc
            , testCase "many attribute-list declarations" $ within 10 do
                let doc =
                        B.concat
                            [ "<!DOCTYPE r ["
                            , BC.pack (concat ["<!ATTLIST r a" ++ i ++ " CDATA \"v\">" | i <- nums 20000])
                            , "]><r/>"
                            ]
                fmap (length . elementAttrs . docRoot) (parse doc) @?= Right 20000
                fmap (length . C.attributes . C.root) (C.parse doc) @?= Right 20000
            , testCase "many declared attributes on elements with many attributes" $ within 10 do
                let attrs = BC.pack (concat [" b" ++ i ++ "='1'" | i <- nums 1000])
                    doc =
                        B.concat
                            [ "<!DOCTYPE r [<!ATTLIST e"
                            , BC.pack (concat [" a" ++ i ++ " CDATA #IMPLIED" | i <- nums 20000])
                            , ">]><r>"
                            , B.concat (replicate 100 (B.concat ["<e", attrs, "/>"]))
                            , "</r>"
                            ]
                _ <- evaluate (force (parse doc))
                fmap C.toDocument (C.parse doc) @?= parse doc
            , testCase "descendants and textContent of a deep tree" $ within 10 do
                let k = 100000
                    Right d = parse (B.concat [B.concat (replicate k "<a>x"), B.concat (replicate k "</a>")])
                length (descendants (docRoot d)) @?= k - 1
                B.length (textContent (docRoot d)) @?= k
            , testCase "namespace resolution: many attributes" $ within 10 do
                let Right d = parse (B.concat ["<a", BC.pack (concat [" x" ++ i ++ "='1'" | i <- nums 50000]), "/>"])
                isRight (resolve d) @? "resolves"
            , testCase "namespace resolution: a prefix declared at every level" $ within 10 do
                let k = 50000
                    open = B.concat [BC.pack ("<p" ++ i ++ ":e xmlns:p" ++ i ++ "='u'>") | i <- nums k]
                    close = B.concat [BC.pack ("</p" ++ i ++ ":e>") | i <- reverse (nums k)]
                    Right d = parse (open <> close)
                isRight (resolve d) @? "resolves"
            ]
        , testGroup
            "memory"
            [ testCase "attribute defaults count against the expansion limit" do
                let doc =
                        B.concat
                            [ "<!DOCTYPE r [<!ATTLIST a"
                            , BC.pack (concat [" d" ++ i ++ " CDATA 'v'" | i <- nums 3000])
                            , ">]><r>"
                            , B.concat (replicate 20000 "<a/>")
                            , "</r>"
                            ]
                messages doc @?= replicate 3 (Just "attributes added from defaults exceed the expansion limit")
            , testCase "the compact DOM stores a default value once, not per element" do
                let doc =
                        B.concat
                            [ "<!DOCTYPE r [<!ATTLIST a b CDATA '&#65;"
                            , B.replicate 1000 0x78
                            , "'>]><r>"
                            , B.concat (replicate 2000 "<a/>")
                            , "</r>"
                            ]
                before <- getAllocationCounter
                r <- evaluate (C.parse doc)
                after <- getAllocationCounter
                fmap C.toDocument r @?= parse doc
                -- copied per element, the values alone would take 2 MB; the
                -- rest is about 1 MB (a little over with GHC 9.6 at -O1)
                assertBool ("allocated " ++ show (before - after)) (before - after < 1500000)
            ]
        , testGroup
            "expansion limit"
            [ testCase "scales with the size of the input" do
                let doc = "<!DOCTYPE a [<!ENTITY e '0123456789'>]><a>&e;&e;&e;</a><!-- padding -->"
                    opts r = defaultParseOptions{optEntityExpansionLimit = 25, optEntityExpansionRatio = r}
                isLeft (parseWith (opts 0) doc) @? "the fixed limit alone rejects it"
                isRight (parseWith (opts 1) doc) @? "one byte per byte of input admits it"
            , testCase "a large document may use entities throughout" do
                let doc = B.concat ["<!DOCTYPE a [<!ENTITY e 'xyz'>]><a>", B.concat (replicate 4000000 "&e;"), "</a>"]
                -- 12 MB of expansion, above the 10 MiB floor, from 12 MB of input
                fmap (B.length . textContent . docRoot) (parse doc) @?= Right 12000000
            , testCase "billion laughs is still rejected" do
                let doc =
                        "<!DOCTYPE a [<!ENTITY a 'aaaaaaaaaa'><!ENTITY b '&a;&a;&a;&a;&a;&a;&a;&a;&a;&a;'>\
                        \<!ENTITY c '&b;&b;&b;&b;&b;&b;&b;&b;&b;&b;'><!ENTITY d '&c;&c;&c;&c;&c;&c;&c;&c;&c;&c;'>\
                        \<!ENTITY e '&d;&d;&d;&d;&d;&d;&d;&d;&d;&d;'><!ENTITY f '&e;&e;&e;&e;&e;&e;&e;&e;&e;&e;'>\
                        \<!ENTITY g '&f;&f;&f;&f;&f;&f;&f;&f;&f;&f;'>]><a>&g;</a>"
                map (fmap ("entity expansion limit exceeded" `isSuffixOf`)) (messages doc) @?= replicate 3 (Just True)
            ]
        , testGroup
            "DTD"
            [ testCase "a standalone document keeps declarations after an unread parameter entity" do
                let pro = "<?xml version=\"1.0\" standalone=\"yes\"?><!DOCTYPE a [ <!ENTITY % pe SYSTEM \"x\"> %pe; "
                fmap (textContent . docRoot) (parse (pro <> "<!ENTITY e \"v\"> ]><a>&e;</a>")) @?= Right "v"
                fmap (attr "b" . docRoot) (parse (pro <> "<!ATTLIST a b CDATA \"d\"> ]><a/>")) @?= Right (Just "d")
            , testCase "otherwise those declarations are ignored, and their entities may be referenced" do
                let pro = "<!DOCTYPE a [ <!ENTITY % pe SYSTEM \"x\"> %pe; <!ENTITY e \"v\"> "
                fmap (textContent . docRoot) (parse (pro <> "]><a>&e;</a>")) @?= Right ""
                fmap (attr "b" . docRoot) (parse (pro <> "<!ATTLIST a b CDATA \"&e;\"> ]><a/>")) @?= Right Nothing
            , testCase "a default may refer to an entity of the external subset" do
                fmap (attr "c" . docRoot) (parse "<!DOCTYPE a SYSTEM \"x\" [<!ATTLIST a c CDATA \"1&f;2\">]><a/>")
                    @?= Right (Just "12")
                messages "<!DOCTYPE a [<!ATTLIST a c CDATA \"&f;\">]><a/>" @?= replicate 3 (Just "undeclared entity 'f'")
            , testCase "an ignored entity declaration still meets the namespace constraints" do
                let Right d = parse "<!DOCTYPE a [<!ENTITY % pe SYSTEM \"x\"> %pe; <!ENTITY p:q \"x\">]><a/>"
                fmap (const ()) (resolve d) @?= Left "colon in entity or notation name: p:q"
            , testCase "resolveWith reads the internal subset with its options" do
                let Right d = parse "<!DOCTYPE a [<!ENTITY % p \"<!ENTITY e 'xxxxxxxxxx'>\"> %p;]><a/>"
                    tight = defaultParseOptions{optEntityExpansionLimit = 5, optEntityExpansionRatio = 0}
                isRight (resolve d) @? "default options"
                either (\e -> "limit" `isInfixOf` e) (const False) (resolveWith tight d) @? "tight options"
            ]
        , testGroup
            "encodings and errors"
            [ testCase "a second byte order mark is rejected in UTF-16 as in UTF-8" do
                let utf16 = B.pack ([0xFF, 0xFE, 0xFF, 0xFE] ++ concatMap (\c -> [c, 0]) (B.unpack "<a/>"))
                isLeft (parse utf16) @? "UTF-16"
                isLeft (parse "\xEF\xBB\xBF\xEF\xBB\xBF<a/>") @? "UTF-8"
            , testCase "error offsets are into the input as given" do
                let offset = either errorOffset (const (-1))
                offset (parse "\xEF\xBB\xBF<a></b>") @?= 8
                offset (C.parse "\xEF\xBB\xBF<a></b>") @?= 8
                offset (SAX.fold SAX.defaultHandler () "\xEF\xBB\xBF<a></b>") @?= 8
                offset (parse "<?xml version='1.0' encoding='latin1'?>\n<a>\xE9\xE9\xE9</b>") @?= 48
                let utf16 = B.pack ([0xFF, 0xFE] ++ concatMap (\c -> [c, 0]) (B.unpack "<a>\n\xE9</b>"))
                offset (parse utf16) @?= 16
                -- a character outside the BMP is four bytes in UTF-16: 2 + 6 + 4 + 4
                let astral = B.pack ([0xFF, 0xFE] ++ concatMap (\c -> [c, 0]) (B.unpack "<a>") ++ [0x3D, 0xD8, 0x00, 0xDE] ++ concatMap (\c -> [c, 0]) (B.unpack "</b>"))
                offset (parse astral) @?= 16
            , testCase "an end tag with the right name and no '>' says so" do
                messages "<a></a" @?= replicate 3 (Just "expected '>' at end of end tag")
                messages "<a></a/>" @?= replicate 3 (Just "expected '>' at end of end tag")
                messages "<a></ab>" @?= replicate 3 (Just "mismatched end tag: expected </a>, found </ab>")
            ]
        ]
