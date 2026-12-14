{- | Byte classification tables, embedded into the binary as primitive string
literals by Template Haskell (see "Text.XML.Fast.Internal.Prim").
-}
module Text.XML.Fast.Internal.Tables (
    stopTable,
    cText,
    cAttrDQ,
    cAttrSQ,
    cName,
    cNameStart,
    cComment,
    cPI,
    cCData,
) where

import Data.Bits ((.|.))
import Data.Word (Word8)

{- | Class bits. A set bit means "stop scanning here" for the scanner classes
and "is a member" for the two name classes.
-}
cText, cAttrDQ, cAttrSQ, cName, cNameStart, cComment, cPI, cCData :: Word8
cText = 0x01
cAttrDQ = 0x02
cAttrSQ = 0x04
cName = 0x08 -- ASCII NameChar
cNameStart = 0x10 -- ASCII NameStartChar
cComment = 0x20
cPI = 0x40
cCData = 0x80

stopTable :: [Word8]
stopTable = map classify [0 .. 255]

classify :: Int -> Word8
classify b =
    foldr
        (.|.)
        0
        [ bit cText (b == lt || b == amp || b == cr || b == rsq || special)
        , bit cAttrDQ (b == dq || b == lt || b == amp || b == tab || b == lf || b == cr || special)
        , bit cAttrSQ (b == sq || b == lt || b == amp || b == tab || b == lf || b == cr || special)
        , bit cName (nameStart || isDigit || b == minus || b == dot)
        , bit cNameStart nameStart
        , bit cComment (b == minus || b == cr || special)
        , bit cPI (b == qm || b == cr || special)
        , bit cCData (b == rsq || b == cr || special)
        ]
  where
    bit m c = if c then m else 0
    -- control characters that are not legal XML characters, and the lead
    -- byte 0xEF that starts the non-characters U+FFFE / U+FFFF
    special = (b < 0x20 && b /= tab && b /= lf && b /= cr) || b == 0xEF
    nameStart = (b >= 0x41 && b <= 0x5A) || (b >= 0x61 && b <= 0x7A) || b == 0x5F || b == 0x3A
    isDigit = b >= 0x30 && b <= 0x39
    lt = 0x3C
    amp = 0x26
    cr = 0x0D
    lf = 0x0A
    tab = 0x09
    rsq = 0x5D
    dq = 0x22
    sq = 0x27
    minus = 0x2D
    dot = 0x2E
    qm = 0x3F
