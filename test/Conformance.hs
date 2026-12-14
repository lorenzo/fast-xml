{- | Runs the W3C XML Conformance Test Suite (fetch it with
@scripts/fetch-xmlts.sh@). The test catalogues are themselves parsed with
fast-xml.

A non-validating processor that does not read external entities must
accept every @valid@ and @invalid@ test and reject every @not-wf@ test
that is standalone (@ENTITIES="none"@). Tests for XML 1.1, for editions
before the fifth, and tests depending on external entities are skipped.
-}
module Conformance (conformanceTests) where

import Control.Monad (filterM)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe)
import Data.Text.Encoding qualified as TE
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath (splitDirectories, takeDirectory, (</>))
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.Namespace (resolve)

suiteDir :: FilePath
suiteDir = "test/xmlts/xmlconf"

catalogues :: [FilePath]
catalogues =
    [ "xmltest/xmltest.xml"
    , "japanese/japanese.xml"
    , "sun/sun-valid.xml"
    , "sun/sun-invalid.xml"
    , "sun/sun-not-wf.xml"
    , "oasis/oasis.xml"
    , "ibm/ibm_oasis_invalid.xml"
    , "ibm/ibm_oasis_not-wf.xml"
    , "ibm/ibm_oasis_valid.xml"
    , "eduni/errata-2e/errata2e.xml"
    , "eduni/errata-3e/errata3e.xml"
    , "eduni/errata-4e/errata4e.xml"
    , "eduni/namespaces/1.0/rmt-ns10.xml"
    , "eduni/namespaces/errata-1e/errata1e.xml"
    , "eduni/misc/ht-bh.xml"
    ]

data Case = Case
    { cId :: String
    , cType :: B.ByteString
    , cFile :: FilePath
    , cDesc :: String
    , cNamespaces :: Bool
    -- ^ also check namespace well-formedness
    }

conformanceTests :: IO TestTree
conformanceTests = do
    present <- doesDirectoryExist suiteDir
    if not present
        then pure $ testCase "W3C conformance suite (skipped: run scripts/fetch-xmlts.sh)" (pure ())
        else testGroup "W3C XML conformance" <$> mapM catalogue catalogues

catalogue :: FilePath -> IO TestTree
catalogue path = do
    bytes <- B.readFile (suiteDir </> path)
    -- some catalogues are external-entity fragments with several top-level
    -- elements: wrap them in a root element
    let wrapped = "<w>" <> dropDecl bytes <> "</w>"
        dropDecl b = if "<?xml" `B.isPrefixOf` b then B.drop 2 (snd (B.breakSubstring "?>" b)) else b
    cat <-
        either
            (fail . (("catalogue " ++ path ++ ": ") ++) . renderError)
            pure
            (either (const (parse wrapped)) Right (parse bytes))
    let base = suiteDir </> takeDirectory path
        cases = [c | t <- descendantsNamed "TEST" (docRoot cat), Just c <- [selected base t]]
    cases' <- filterM (doesFileExist . cFile) cases
    pure $ testGroup path (map run cases')

selected :: FilePath -> Element -> Maybe Case
selected base t
    | ty `notElem` ["valid", "invalid", "not-wf"] = Nothing
    | get "ENTITIES" "none" /= "none" = Nothing
    | get "VERSION" "1.0" /= "1.0" = Nothing
    | get "RECOMMENDATION" "XML1.0" `elem` ["XML1.1", "NS1.1"] = Nothing
    | Just ed <- attr "EDITION" t, "5" `notElem` BC.words ed = Nothing
    | otherwise =
        Just
            Case
                { cId = BC.unpack (get "ID" "?")
                , cType = ty
                , cFile = base </> BC.unpack (get "URI" "")
                , cDesc = unwords (words (BC.unpack (textContent t)))
                , cNamespaces = "namespaces" `elem` splitDirectories base && get "NAMESPACE" "yes" /= "no"
                }
  where
    ty = get "TYPE" ""
    get k d = fromMaybe d (attr k t)

run :: Case -> TestTree
run c = testCase (cId c) do
    input <- B.readFile (cFile c)
    let result = do
            d <- parse input
            if cNamespaces c
                then either (\m -> Left (XmlError 0 1 1 ("namespace error: " ++ m))) (const (Right d)) (resolve d)
                else Right d
    -- the compact DOM must agree with the regular one on every input
    case (parse input, C.parse input) of
        (Right d, Right cd)
            | C.toDocument cd /= d -> assertFailure "compact DOM differs from DOM"
            | not (all textAgrees (allNodes (C.root cd))) -> assertFailure "compact DOM Text accessors differ"
        (Right _, Left e) -> assertFailure ("compact DOM rejected: " ++ renderError e)
        (Left _, Right _) -> assertFailure "compact DOM accepted a document the DOM rejected"
        _ -> pure ()
    case (cType c, result) of
        ("not-wf", Right _) -> assertFailure ("accepted a not-well-formed document: " ++ cDesc c)
        ("not-wf", Left _) -> pure ()
        (_, Left e) -> assertFailure ("rejected a well-formed document (" ++ cDesc c ++ "): " ++ renderError e)
        (_, Right _) -> pure ()

-- | Every node of a compact tree.
allNodes :: C.Node -> [C.Node]
allNodes n = n : concatMap allNodes (C.children n)

-- | The Text accessors agree with decoding the ByteString ones.
textAgrees :: C.Node -> Bool
textAgrees n =
    C.textT n == TE.decodeUtf8 (C.text n)
        && C.textContentT n == TE.decodeUtf8 (C.textContent n)
