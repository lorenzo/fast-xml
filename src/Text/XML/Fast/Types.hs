{- | The document model.

All names and character data are UTF-8 encoded strict 'ByteString's. When a
value did not need any decoding (no entity or character references, no
line-ending normalisation), it is a zero-copy slice of the input buffer,
and keeps the whole input alive: see "Text.XML.Fast#memory". Use
'Data.ByteString.copy' for single strings, or 'copyElement' for a subtree,
to keep a small piece of a large document without the rest of it.
-}
module Text.XML.Fast.Types (
    -- * Documents
    Document (..),
    Prolog (..),
    XmlDecl (..),
    Doctype (..),
    ExternalID (..),
    Misc (..),

    -- * Content
    Element (..),
    Attribute (..),
    Node (..),
    Instruction (..),
    copyElement,

    -- * Errors
    XmlError (..),
    renderError,

    -- * Options
    ParseOptions (..),
    defaultParseOptions,
    EntityText,
    entityText,
    entityTextUtf8,
) where

import Control.DeepSeq (NFData (..))
import Control.Exception (Exception (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe qualified as BU
import Data.Map.Strict qualified as M
import GHC.Generics (Generic)

import Text.XML.Fast.Internal.EntityText (EntityText, entityText, entityTextUtf8)

-- | A complete XML document.
data Document = Document
    { docProlog :: Prolog
    , docRoot :: Element
    , docEpilog :: [Misc]
    -- ^ Comments and processing instructions after the root element.
    }
    deriving (Eq, Show, Generic, NFData)

-- | Everything that precedes the root element.
data Prolog = Prolog
    { prologDecl :: (Maybe XmlDecl)
    , prologBefore :: [Misc]
    -- ^ Comments and processing instructions before the doctype.
    , prologDoctype :: (Maybe Doctype)
    , prologAfter :: [Misc]
    -- ^ Comments and processing instructions between the doctype and the root.
    }
    deriving (Eq, Show, Generic, NFData)

-- | The @<?xml ...?>@ declaration.
data XmlDecl = XmlDecl
    { declVersion :: ByteString
    , declEncoding :: (Maybe ByteString)
    , declStandalone :: (Maybe Bool)
    }
    deriving (Eq, Show, Generic, NFData)

{- | The document type declaration.

The internal subset is processed (entity and attribute-list declarations
take effect) and also kept verbatim in 'doctypeInternalSubset' so the
document can be rendered back faithfully.
-}
data Doctype = Doctype
    { doctypeName :: ByteString
    , doctypeExternalID :: (Maybe ExternalID)
    , doctypeInternalSubset :: (Maybe ByteString)
    }
    deriving (Eq, Show, Generic, NFData)

data ExternalID
    = SystemID ByteString
    | -- | public identifier, system literal
      PublicID ByteString ByteString
    deriving (Eq, Show, Generic, NFData)

-- | Miscellaneous items allowed outside the root element.
data Misc
    = MiscComment ByteString
    | MiscInstruction Instruction
    deriving (Eq, Show, Generic, NFData)

-- | A processing instruction @<?target data?>@.
data Instruction = Instruction
    { piTarget :: {-# UNPACK #-} ByteString
    , piData :: {-# UNPACK #-} ByteString
    }
    deriving (Eq, Show, Generic)

instance NFData Instruction where
    rnf (Instruction _ _) = ()

data Element = Element
    { elementName :: {-# UNPACK #-} ByteString
    -- ^ The qualified name exactly as written (e.g. @soap:Envelope@).
    , elementAttrs :: [Attribute]
    -- ^ In document order, followed by defaulted attributes from the DTD.
    , elementChildren :: [Node]
    }
    deriving (Eq, Show, Generic)

-- Hand-written so that unpacked fields (already in normal form, thanks to
-- StrictData) are not re-boxed just to be forced.
instance NFData Element where
    rnf (Element _ as cs) = rnf as `seq` rnf cs

{- | A copy of an element whose strings live in one new buffer of their total
size, instead of pointing into the input. Keep the copy of the part of a
large document you need, drop the rest, and the input can be freed (see
"Text.XML.Fast#memory"). The copy is equal to the original.
-}
copyElement :: Element -> Element
copyElement e0 = fst (element e0 0)
  where
    -- B.concat returns a single non-empty string as it is, without copying
    buf = case filter (not . B.null) (elementStrings e0 []) of
        [x] -> B.copy x
        xs -> B.concat xs
    take' s off
        | B.null s = (B.empty, off)
        | otherwise = let n = B.length s in (BU.unsafeTake n (BU.unsafeDrop off buf), off + n)
    element (Element n as cs) off0 =
        let (n', off1) = take' n off0
            (as', off2) = mapAcc attr as off1
            (cs', off3) = mapAcc node cs off2
         in (Element n' as' cs', off3)
    attr (Attribute n v) off0 =
        let (n', off1) = take' n off0
            (v', off2) = take' v off1
         in (Attribute n' v', off2)
    node nd off = case nd of
        NodeElement e -> let (e', o) = element e off in (NodeElement e', o)
        NodeText t -> let (t', o) = take' t off in (NodeText t', o)
        NodeCData t -> let (t', o) = take' t off in (NodeCData t', o)
        NodeComment t -> let (t', o) = take' t off in (NodeComment t', o)
        NodeInstruction (Instruction a b) ->
            let (a', o1) = take' a off
                (b', o2) = take' b o1
             in (NodeInstruction (Instruction a' b'), o2)
    mapAcc _ [] off = ([], off)
    mapAcc f (x : xs) off =
        let (y, off1) = f x off
            (ys, off2) = mapAcc f xs off1
         in (y : ys, off2)

-- | The strings of an element in the order 'copyElement' lays them out.
elementStrings :: Element -> [ByteString] -> [ByteString]
elementStrings (Element n as cs) rest =
    n : foldr (\(Attribute a v) r -> a : v : r) (foldr node rest cs) as
  where
    node nd r = case nd of
        NodeElement e -> elementStrings e r
        NodeText t -> t : r
        NodeCData t -> t : r
        NodeComment t -> t : r
        NodeInstruction (Instruction a b) -> a : b : r

{- | An attribute with its normalised value (references expanded,
whitespace normalised as required by XML 1.0 §3.3.3).
-}
data Attribute = Attribute
    { attrName :: {-# UNPACK #-} ByteString
    , attrValue :: {-# UNPACK #-} ByteString
    }
    deriving (Eq, Show, Generic)

instance NFData Attribute where
    rnf (Attribute _ _) = ()

data Node
    = NodeElement {-# UNPACK #-} Element
    | {- | Character data with references decoded and line endings normalised.
      Adjacent character data is always merged into a single node.
      -}
      NodeText {-# UNPACK #-} ByteString
    | NodeCData {-# UNPACK #-} ByteString
    | NodeComment {-# UNPACK #-} ByteString
    | NodeInstruction {-# UNPACK #-} Instruction
    deriving (Eq, Show, Generic)

instance NFData Node where
    rnf = \case
        NodeElement e -> rnf e
        _ -> ()

-- | A parse error.
data XmlError = XmlError
    { errorOffset :: Int
    {- ^ Byte offset into the input at which the error was detected: into the
    bytes given to the parser, also when they start with a byte order mark
    or were transcoded from UTF-16 or ISO-8859-1.
    -}
    , errorLine :: Int
    -- ^ 1-based line.
    , errorColumn :: Int
    -- ^ 1-based column, counted in characters.
    , errorMessage :: String
    }
    deriving (Eq, Show, Generic, NFData)

renderError :: XmlError -> String
renderError (XmlError _ l c m) = show l ++ ":" ++ show c ++ ": " ++ m

-- | Thrown by the streaming adapters (@fast-xml-conduit@, @fast-xml-streamly@).
instance Exception XmlError where
    displayException = renderError

data ParseOptions = ParseOptions
    { optEntityExpansionLimit :: Int
    {- ^ Bytes of entity replacement text that may be expanded while parsing
    one document, at the least, whatever its size: the limit is the larger
    of this and 'optEntityExpansionRatio' times the size of the input.
    Attributes added from @\<!ATTLIST\>@ defaults count too. Guards against
    \"billion laughs\" and quadratic-blowup attacks, while a large document
    may use entities in proportion to its size. Default: 10 MiB.
    -}
    , optEntityExpansionRatio :: Int
    {- ^ Bytes that may be expanded per byte of input (see
    'optEntityExpansionLimit'). Default: 5, so that expanding a document
    can make it at most about six times larger.
    -}
    , optEntityDepthLimit :: Int
    -- ^ Maximum nesting depth of entity references. Default: 64.
    , optProcessDoctype :: Bool
    {- ^ Process entity and attribute-list declarations in the internal DTD
    subset. When 'False' the subset is still checked for well-formedness
    but declarations are ignored, so only the predefined entities are
    available. Default: 'True'.
    -}
    , optExtraEntities :: M.Map ByteString EntityText
    {- ^ Replacement text for general entities that the document uses but
    does not declare, by name: for example the HTML entities (@nbsp@,
    @eacute@, ...), which 'Text.XML.Fast.XHTML.htmlEntities' has, for
    documents that use them without a DTD. The text is
    inserted as character data, as it is: it is not parsed for markup or
    references (in attribute values, its tabs and line ends become spaces,
    as for declared entities). Entities the document declares, and the
    five predefined ones, take precedence. Expansions count towards
    'optEntityExpansionLimit'. Default: empty.
    -}
    }
    deriving (Eq, Show, Generic, NFData)

defaultParseOptions :: ParseOptions
defaultParseOptions =
    ParseOptions
        { optEntityExpansionLimit = 10 * 1024 * 1024
        , optEntityExpansionRatio = 5
        , optEntityDepthLimit = 64
        , optProcessDoctype = True
        , optExtraEntities = M.empty
        }
