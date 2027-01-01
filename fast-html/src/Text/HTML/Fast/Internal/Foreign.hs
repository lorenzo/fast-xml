-- | The names in SVG and MathML that are not in lower case.
module Text.HTML.Fast.Internal.Foreign (
    Namespace (..),
    foreignName,
    foreignAttribute,
    endsForeign,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Map.Strict qualified as M
import Data.Set qualified as S

import Text.XML.Fast.Types (Attribute (..))

data Namespace = HTML | SVG | MathML
    deriving (Eq, Show)

-- | The name of an element, given in lower case.
foreignName :: Namespace -> B.ByteString -> B.ByteString
foreignName ns n = case ns of
    SVG -> M.findWithDefault n n svgElements
    _ -> n

-- | An attribute with its name as it is in this namespace, given in lower case.
foreignAttribute :: Namespace -> Attribute -> Attribute
foreignAttribute ns a@(Attribute n v) = case ns of
    HTML -> a
    SVG -> Attribute (M.findWithDefault n n svgAttributes) v
    MathML -> if n == "definitionurl" then Attribute "definitionURL" v else a

{- | Whether the start tag of this HTML element ends the SVG or MathML that it
is in.
-}
endsForeign :: B.ByteString -> [Attribute] -> Bool
endsForeign n as
    | n == "font" = any ((`elem` ["color", "face", "size"]) . attrName) as
    | otherwise = n `S.member` htmlOnly

htmlOnly :: S.Set B.ByteString
htmlOnly =
    (S.fromList . BC.words)
        "b big blockquote body br center code dd div dl dt em embed h1 h2 h3 h4 h5 h6 head hr i \
        \img li listing menu meta nobr ol p pre ruby s small span strong strike sub sup table tt \
        \u ul var"
{-# NOINLINE htmlOnly #-}

byLowerCase :: B.ByteString -> M.Map B.ByteString B.ByteString
byLowerCase ns = M.fromList [(BC.map toLower n, n) | n <- BC.words ns]

svgElements :: M.Map B.ByteString B.ByteString
svgElements =
    byLowerCase
        "altGlyph altGlyphDef altGlyphItem animateColor animateMotion animateTransform \
        \clipPath feBlend feColorMatrix feComponentTransfer feComposite feConvolveMatrix \
        \feDiffuseLighting feDisplacementMap feDistantLight feDropShadow feFlood feFuncA \
        \feFuncB feFuncG feFuncR feGaussianBlur feImage feMerge feMergeNode feMorphology \
        \feOffset fePointLight feSpecularLighting feSpotLight feTile feTurbulence \
        \foreignObject glyphRef linearGradient radialGradient textPath"
{-# NOINLINE svgElements #-}

svgAttributes :: M.Map B.ByteString B.ByteString
svgAttributes =
    byLowerCase
        "attributeName attributeType baseFrequency baseProfile calcMode clipPathUnits \
        \diffuseConstant edgeMode filterUnits glyphRef gradientTransform gradientUnits \
        \kernelMatrix kernelUnitLength keyPoints keySplines keyTimes lengthAdjust \
        \limitingConeAngle markerHeight markerUnits markerWidth maskContentUnits maskUnits \
        \numOctaves pathLength patternContentUnits patternTransform patternUnits pointsAtX \
        \pointsAtY pointsAtZ preserveAlpha preserveAspectRatio primitiveUnits refX refY \
        \repeatCount repeatDur requiredExtensions requiredFeatures specularConstant \
        \specularExponent spreadMethod startOffset stdDeviation stitchTiles surfaceScale \
        \systemLanguage tableValues targetX targetY textLength viewBox viewTarget \
        \xChannelSelector yChannelSelector zoomAndPan"
{-# NOINLINE svgAttributes #-}
