
-- | The document model.
--
-- All names and character data are UTF-8 encoded strict 'ByteString's. When a
-- value did not need any decoding (no entity or character references, no
-- line-ending normalisation), it is a zero-copy slice of the input buffer.
-- Use 'Data.ByteString.copy' if you need to retain a small piece of a large
-- document without keeping the whole input alive.
module Text.XML.Fast.Types
  ( -- * Documents
    Document (..)
  , Prolog (..)
  , XmlDecl (..)
  , Doctype (..)
  , ExternalID (..)
  , Misc (..)
    -- * Content
  , Element (..)
  , Attribute (..)
  , Node (..)
  , Instruction (..)
    -- * Errors
  , XmlError (..)
  , renderError
    -- * Options
  , ParseOptions (..)
  , defaultParseOptions
  ) where

import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import GHC.Generics (Generic)

-- | A complete XML document.
data Document = Document
  { docProlog :: Prolog
  , docRoot   :: Element
  , docEpilog :: [Misc]
    -- ^ Comments and processing instructions after the root element.
  }
  deriving (Eq, Show, Generic, NFData)

-- | Everything that precedes the root element.
data Prolog = Prolog
  { prologDecl    :: (Maybe XmlDecl)
  , prologBefore  :: [Misc]
    -- ^ Comments and processing instructions before the doctype.
  , prologDoctype :: (Maybe Doctype)
  , prologAfter   :: [Misc]
    -- ^ Comments and processing instructions between the doctype and the root.
  }
  deriving (Eq, Show, Generic, NFData)

-- | The @<?xml ...?>@ declaration.
data XmlDecl = XmlDecl
  { declVersion    :: ByteString
  , declEncoding   :: (Maybe ByteString)
  , declStandalone :: (Maybe Bool)
  }
  deriving (Eq, Show, Generic, NFData)

-- | The document type declaration.
--
-- The internal subset is processed (entity and attribute-list declarations
-- take effect) and also kept verbatim in 'doctypeInternalSubset' so the
-- document can be rendered back faithfully.
data Doctype = Doctype
  { doctypeName           :: ByteString
  , doctypeExternalID     :: (Maybe ExternalID)
  , doctypeInternalSubset :: (Maybe ByteString)
  }
  deriving (Eq, Show, Generic, NFData)

data ExternalID
  = SystemID ByteString
  | PublicID ByteString ByteString
    -- ^ public identifier, system literal
  deriving (Eq, Show, Generic, NFData)

-- | Miscellaneous items allowed outside the root element.
data Misc
  = MiscComment ByteString
  | MiscInstruction Instruction
  deriving (Eq, Show, Generic, NFData)

-- | A processing instruction @<?target data?>@.
data Instruction = Instruction
  { piTarget :: {-# UNPACK #-} ByteString
  , piData   :: {-# UNPACK #-} ByteString
  }
  deriving (Eq, Show, Generic)

instance NFData Instruction where
  rnf (Instruction _ _) = ()

data Element = Element
  { elementName     :: {-# UNPACK #-} ByteString
    -- ^ The qualified name exactly as written (e.g. @soap:Envelope@).
  , elementAttrs    :: [Attribute]
    -- ^ In document order, followed by defaulted attributes from the DTD.
  , elementChildren :: [Node]
  }
  deriving (Eq, Show, Generic)

-- Hand-written so that unpacked fields (already in normal form, thanks to
-- StrictData) are not re-boxed just to be forced.
instance NFData Element where
  rnf (Element _ as cs) = rnf as `seq` rnf cs

-- | An attribute with its normalised value (references expanded,
-- whitespace normalised as required by XML 1.0 §3.3.3).
data Attribute = Attribute
  { attrName  :: {-# UNPACK #-} ByteString
  , attrValue :: {-# UNPACK #-} ByteString
  }
  deriving (Eq, Show, Generic)

instance NFData Attribute where
  rnf (Attribute _ _) = ()

data Node
  = NodeElement {-# UNPACK #-} Element
  | NodeText {-# UNPACK #-} ByteString
    -- ^ Character data with references decoded and line endings normalised.
    -- Adjacent character data is always merged into a single node.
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
  { errorOffset  :: Int
    -- ^ Byte offset into the (UTF-8) input at which the error was detected.
  , errorLine    :: Int
    -- ^ 1-based line.
  , errorColumn  :: Int
    -- ^ 1-based column, counted in characters.
  , errorMessage :: String
  }
  deriving (Eq, Show, Generic, NFData)

renderError :: XmlError -> String
renderError (XmlError _ l c m) = show l ++ ":" ++ show c ++ ": " ++ m

data ParseOptions = ParseOptions
  { optEntityExpansionLimit :: Int
    -- ^ Maximum total number of bytes of entity replacement text that may be
    -- expanded while parsing one document. Guards against \"billion laughs\"
    -- and quadratic-blowup attacks. Default: 10 MiB.
  , optEntityDepthLimit     :: Int
    -- ^ Maximum nesting depth of entity references. Default: 64.
  , optProcessDoctype       :: Bool
    -- ^ Process entity and attribute-list declarations in the internal DTD
    -- subset. When 'False' the subset is still checked for well-formedness
    -- but declarations are ignored, so only the predefined entities are
    -- available. Default: 'True'.
  }
  deriving (Eq, Show, Generic, NFData)

defaultParseOptions :: ParseOptions
defaultParseOptions = ParseOptions
  { optEntityExpansionLimit = 10 * 1024 * 1024
  , optEntityDepthLimit     = 64
  , optProcessDoctype       = True
  }
