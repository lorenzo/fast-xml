{- | Escaping, for any kind of builder: given how that takes a string. This is
for "Text.XML.Fast.Render" and "Text.XML.Fast.XHTML".
-}
module Text.XML.Fast.Internal.Escape (
    escapeTextWith,
    escapeAttrWith,
) where

import Data.ByteString qualified as B
import Data.String (IsString)
import Data.Word (Word8)

escapeTextWith :: (Monoid b, IsString b) => (B.ByteString -> b) -> B.ByteString -> b
escapeTextWith string = escapeWith string needs esc
  where
    needs w = w == 0x26 || w == 0x3C || w == 0x3E || w == 0x0D
    esc = \case
        0x26 -> "&amp;"
        0x3C -> "&lt;"
        0x3E -> "&gt;"
        _ -> "&#xD;"
{-# INLINE escapeTextWith #-}

escapeAttrWith :: (Monoid b, IsString b) => (B.ByteString -> b) -> B.ByteString -> b
escapeAttrWith string = escapeWith string needs esc
  where
    needs w = w == 0x26 || w == 0x3C || w == 0x22 || w == 0x09 || w == 0x0A || w == 0x0D
    esc = \case
        0x26 -> "&amp;"
        0x3C -> "&lt;"
        0x22 -> "&quot;"
        0x09 -> "&#x9;"
        0x0A -> "&#xA;"
        _ -> "&#xD;"
{-# INLINE escapeAttrWith #-}

escapeWith :: Monoid b => (B.ByteString -> b) -> (Word8 -> Bool) -> (Word8 -> b) -> B.ByteString -> b
escapeWith string needs esc = go
  where
    go s = case B.findIndex needs s of
        Nothing -> string s
        Just i -> string (B.take i s) <> esc (B.index s i) <> go (B.drop (i + 1) s)
{-# INLINE escapeWith #-}
