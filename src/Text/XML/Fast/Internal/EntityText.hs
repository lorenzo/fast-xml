{-# LANGUAGE DerivingStrategies #-}

{- | The type of the replacement text in 'optExtraEntities'. The constructor
is only for the library: "Text.XML.Fast.Types" exports the type without it.
-}
module Text.XML.Fast.Internal.EntityText (
    EntityText (..),
    entityText,
    entityTextUtf8,
) where

import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE

{- | The replacement text of an entity, made with 'entityText'. It is always
valid UTF-8, which the parser relies on.

There is deliberately no 'Data.String.IsString' instance: a literal like
@"\\xC2\\xA0"@, the bytes of a no-break space, would be read as two
characters. Nor is there a 'GHC.Generics.Generic' one, which could make a
value from any bytes.
-}
newtype EntityText = EntityText ByteString
    deriving newtype (Eq, Ord, NFData)

-- | Shown as the call to 'entityText' that makes it.
instance Show EntityText where
    showsPrec d (EntityText t) = showParen (d > 10) (showString "entityText " . showsPrec 11 (TE.decodeUtf8 t))

{- | Text to use for an entity. Its characters should be legal in XML, which is
not checked.
-}
entityText :: Text -> EntityText
entityText = EntityText . TE.encodeUtf8

-- | The text as UTF-8, as it is inserted into the document.
entityTextUtf8 :: EntityText -> ByteString
entityTextUtf8 (EntityText t) = t
