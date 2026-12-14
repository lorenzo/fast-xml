{- | Namespaces in XML 1.0 (third edition): resolving prefixed names to
expanded names, with all namespace well-formedness constraints checked.

Resolution is a separate pass over the DOM, so documents that do not use
namespaces pay nothing for it.
-}
module Text.XML.Fast.Namespace (
    QName (..),
    NElement (..),
    NAttribute (..),
    NNode (..),
    resolve,
    resolveElement,
    xmlNamespace,
    xmlnsNamespace,
) where

import Control.DeepSeq (NFData)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import GHC.Generics (Generic)

import Text.XML.Fast.Internal.Lexer (subsetEntityNames)
import Text.XML.Fast.Types

-- | An expanded name. Equality and ordering ignore the prefix.
data QName = QName
    { qnNamespace :: Maybe B.ByteString
    , qnLocal :: B.ByteString
    , qnPrefix :: Maybe B.ByteString
    }
    deriving (Show, Generic, NFData)

instance Eq QName where
    QName a b _ == QName c d _ = a == c && b == d

instance Ord QName where
    compare (QName a b _) (QName c d _) = compare (a, b) (c, d)

data NElement = NElement
    { neName :: QName
    , neAttrs :: [NAttribute]
    -- ^ excluding namespace declarations
    , neNamespaces :: [(Maybe B.ByteString, B.ByteString)]
    {- ^ namespace declarations on this element: (prefix, URI); 'Nothing' is
    the default namespace, an empty URI undeclares it
    -}
    , neChildren :: [NNode]
    }
    deriving (Eq, Show, Generic, NFData)

data NAttribute = NAttribute
    { naName :: QName
    , naValue :: B.ByteString
    }
    deriving (Eq, Show, Generic, NFData)

data NNode
    = NNodeElement NElement
    | NNodeText B.ByteString
    | NNodeCData B.ByteString
    | NNodeComment B.ByteString
    | NNodeInstruction Instruction
    deriving (Eq, Show, Generic, NFData)

xmlNamespace, xmlnsNamespace :: B.ByteString
xmlNamespace = "http://www.w3.org/XML/1998/namespace"
xmlnsNamespace = "http://www.w3.org/2000/xmlns/"

{- | Resolve the root element of a document. Also checks the namespace
constraints outside the root: no colons in processing instruction targets
or in entity and notation names declared in the internal subset.
-}
resolve :: Document -> Either String NElement
resolve (Document pro root epi) = do
    mapM_ misc (prologBefore pro ++ prologAfter pro ++ epi)
    case prologDoctype pro >>= doctypeInternalSubset of
        Just sub
            | (n : _) <- filter (BC.elem ':') (subsetEntityNames sub) ->
                Left ("colon in entity or notation name: " ++ BC.unpack n)
        _ -> pure ()
    resolveElement root
  where
    misc (MiscInstruction i)
        | BC.elem ':' (piTarget i) =
            Left ("colon in processing instruction target: " ++ BC.unpack (piTarget i))
    misc _ = pure ()

{- | Resolve an element (assumed to have no namespace bindings in scope other
than the built-in @xml@ prefix).
-}
resolveElement :: Element -> Either String NElement
resolveElement = go [(Just "xml", xmlNamespace)]
  where
    go scope (Element n attrs kids) = do
        decls <- traverse declaration [a | a <- attrs, isDecl (attrName a)]
        let scope' = decls ++ scope
        ename <- qualify True scope' n
        nattrs <-
            traverse
                (\(Attribute k v) -> (`NAttribute` v) <$> qualify False scope' k)
                [a | a <- attrs, not (isDecl (attrName a))]
        checkUnique nattrs
        nkids <- traverse (node scope') kids
        pure (NElement ename nattrs decls nkids)

    node scope = \case
        NodeElement e -> NNodeElement <$> go scope e
        NodeText t -> pure (NNodeText t)
        NodeCData t -> pure (NNodeCData t)
        NodeComment t -> pure (NNodeComment t)
        NodeInstruction i -> do
            if BC.elem ':' (piTarget i)
                then Left ("colon in processing instruction target: " ++ BC.unpack (piTarget i))
                else pure (NNodeInstruction i)

    isDecl k = k == "xmlns" || "xmlns:" `B.isPrefixOf` k

    declaration (Attribute k v)
        | k == "xmlns" =
            if v == xmlNamespace || v == xmlnsNamespace
                then Left ("cannot bind the default namespace to " ++ BC.unpack v)
                else pure (Nothing, v)
        | otherwise = do
            let p = B.drop 6 k
            checkNCName p
            case () of
                _
                    | p == "xmlns" -> Left "the 'xmlns' prefix must not be declared"
                    | p == "xml" && v /= xmlNamespace -> Left "the 'xml' prefix cannot be rebound"
                    | p /= "xml" && v == xmlNamespace -> Left ("prefix '" ++ BC.unpack p ++ "' cannot be bound to the xml namespace")
                    | v == xmlnsNamespace -> Left "the xmlns namespace cannot be bound"
                    | B.null v -> Left ("prefix '" ++ BC.unpack p ++ "' cannot be undeclared in XML 1.0")
                    | otherwise -> pure (Just p, v)

    qualify isElem scope n = case BC.elemIndex ':' n of
        Nothing -> pure $ QName (if isElem then nonEmpty (lookup Nothing scope) else Nothing) n Nothing
        Just i -> do
            let p = B.take i n
                l = B.drop (i + 1) n
            checkNCName p
            checkNCName l
            case lookup (Just p) scope of
                Just uri -> pure (QName (Just uri) l (Just p))
                Nothing -> Left ("undeclared namespace prefix '" ++ BC.unpack p ++ "'")

    nonEmpty (Just u) | not (B.null u) = Just u
    nonEmpty _ = Nothing

    checkNCName s
        | B.null s = Left "empty prefix or local name"
        | BC.elem ':' s = Left ("more than one colon in name: " ++ BC.unpack s)
        | otherwise = pure ()

    checkUnique as = case dup (map naName as) of
        Nothing -> pure ()
        Just q -> Left ("duplicate attribute {" ++ maybe "" BC.unpack (qnNamespace q) ++ "}" ++ BC.unpack (qnLocal q))
    dup [] = Nothing
    dup (q : qs) = if q `elem` qs then Just q else dup qs
