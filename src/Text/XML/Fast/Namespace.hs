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
    resolveWith,
    resolveElement,
    xmlNamespace,
    xmlnsNamespace,
) where

import Control.DeepSeq (NFData)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import GHC.Generics (Generic)

import Text.XML.Fast.Internal.DTD (subsetNames)
import Text.XML.Fast.Internal.Prim (isNameStartCode)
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
(in the internal subset too) or in entity and notation names declared in
the internal subset.

The internal subset is read again for those names, with
'defaultParseOptions': use 'resolveWith' for a document that needed other
limits to parse.
-}
resolve :: Document -> Either String NElement
resolve = resolveWith defaultParseOptions

-- | 'resolve', reading the internal subset with the given options.
resolveWith :: ParseOptions -> Document -> Either String NElement
resolveWith opts (Document pro root epi) = do
    mapM_ misc (prologBefore pro ++ prologAfter pro ++ epi)
    case prologDoctype pro >>= doctypeInternalSubset of
        Nothing -> pure ()
        Just sub -> do
            (names, targets) <- either (Left . ("cannot read the internal subset: " ++)) Right (subsetNames opts sub)
            case filter (BC.elem ':') names of
                n : _ -> Left ("colon in entity or notation name: " ++ BC.unpack n)
                [] -> pure ()
            mapM_ target targets
    resolveElement root
  where
    misc (MiscInstruction i) = target (piTarget i)
    misc _ = pure ()
    target t
        | BC.elem ':' t = Left ("colon in processing instruction target: " ++ BC.unpack t)
        | otherwise = pure ()

{- | Resolve an element (assumed to have no namespace bindings in scope other
than the built-in @xml@ prefix).
-}
resolveElement :: Element -> Either String NElement
resolveElement = go (M.singleton (Just "xml") xmlNamespace)
  where
    go scope (Element n attrs kids) = do
        decls <- traverse declaration [a | a <- attrs, isDecl (attrName a)]
        let scope' = if null decls then scope else M.union (M.fromList decls) scope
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
        Nothing -> pure $ QName (if isElem then nonEmpty (M.lookup Nothing scope) else Nothing) n Nothing
        Just i -> do
            let p = B.take i n
                l = B.drop (i + 1) n
            checkNCName p
            checkNCName l
            case M.lookup (Just p) scope of
                Just uri -> pure (QName (Just uri) l (Just p))
                Nothing -> Left ("undeclared namespace prefix '" ++ BC.unpack p ++ "'")

    nonEmpty (Just u) | not (B.null u) = Just u
    nonEmpty _ = Nothing

    -- the lexer checked the characters of the whole name, and that its first
    -- one can start a name; the part after a colon must start a name too
    checkNCName s
        | B.null s = Left "empty prefix or local name"
        | BC.elem ':' s = Left ("more than one colon in name: " ++ BC.unpack s)
        | not (isNameStartCode (firstCodePoint s)) = Left ("prefix or local name cannot start with its first character: " ++ BC.unpack s)
        | otherwise = pure ()

    checkUnique as = case dup (map naName as) of
        Nothing -> pure ()
        Just q -> Left ("duplicate attribute {" ++ maybe "" BC.unpack (qnNamespace q) ++ "}" ++ BC.unpack (qnLocal q))
    dup = dupFrom S.empty
    dupFrom _ [] = Nothing
    dupFrom seen (q : qs)
        | S.member q seen = Just q
        | otherwise = dupFrom (S.insert q seen) qs

-- | The first code point of a non-empty UTF-8 string.
firstCodePoint :: B.ByteString -> Int
firstCodePoint s = case B.unpack (B.take 4 s) of
    w : rest
        | w < 0x80 -> fromIntegral w
        | w < 0xE0 -> continue (fromIntegral w .&. 0x1F) (take 1 rest)
        | w < 0xF0 -> continue (fromIntegral w .&. 0x0F) (take 2 rest)
        | otherwise -> continue (fromIntegral w .&. 0x07) (take 3 rest)
    [] -> 0
  where
    continue = foldl (\acc c -> acc `shiftL` 6 .|. (fromIntegral c .&. 0x3F))
