-- | The names in SVG and MathML that are not in lower case.
module Text.HTML.Fast.Internal.Foreign (
    Namespace (..),
    foreignName,
    foreignAttribute,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Map.Strict qualified as M

data Namespace = HTML | SVG | MathML
    deriving (Eq, Enum, Show)

-- | The name of an element, given in lower case.
foreignName :: Namespace -> B.ByteString -> B.ByteString
foreignName ns n = case ns of
    SVG -> M.findWithDefault n n svgElements
    _ -> n

-- | The name of an attribute, given in lower case.
foreignAttribute :: Namespace -> B.ByteString -> B.ByteString
foreignAttribute ns n = case ns of
    HTML -> n
    SVG -> M.findWithDefault n n svgAttributes
    MathML -> if n == "definitionurl" then "definitionURL" else n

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
