{- | The names in SVG and MathML that are not in lower case, such as
@linearGradient@ and @viewBox@.

HTML ignores the case of names. The trees of "Text.HTML.Fast" have these names
as they should be, but the tokens of "Text.HTML.Fast.Tokenizer" have all names
in lower case, since a token does not tell where it is. Before such tokens are
written as a page again, or as SVG, this puts the names right:

@
foreignNames :: [Token] -> [Token]
foreignNames = go []
  where
    -- with the @svg@ and @math@ elements that are open, the innermost first
    go open (t : ts) = case t of
        StartTag n as closed
            | Just ns \<- lookup n roots -> rename ns n as closed : go (if closed then open else ns : open) ts
            | ns : _ \<- open -> rename ns n as closed : go open ts
        EndTag n
            | Just ns \<- lookup n roots -> t : go (drop 1 (dropWhile (\/= ns) open)) ts
            | ns : _ \<- open -> EndTag (foreignName ns n) : go open ts
        _ -> t : go open ts
    go _ [] = []
    roots = [("svg", SVG), ("math", MathML)]
    rename ns n as = StartTag (foreignName ns n) [Attribute (foreignAttribute ns a) v | Attribute a v \<- as]
@

That also goes over the HTML in a @foreignObject@, which does no harm: HTML has
no names that differ from these only by case.
-}
module Text.HTML.Fast.Foreign (
    Namespace (..),
    foreignName,
    foreignAttribute,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Map.Strict qualified as M

-- | The vocabulary that an element is of.
data Namespace = HTML | SVG | MathML
    deriving (Eq, Enum, Show)

-- | The name of an element, given in lower case. Names that are not in the
-- tables of the HTML standard stay as they are.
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
