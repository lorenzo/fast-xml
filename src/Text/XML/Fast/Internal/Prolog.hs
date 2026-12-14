{-# LANGUAGE TemplateHaskell #-}

{- | Document framing: the prolog (XML declaration, comments and processing
instructions, document type declaration) and what may follow the root
element.
-}
module Text.XML.Fast.Internal.Prolog (
    prolog,
    miscs,
    rootOpener,
    documentEnd,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import FlatParse.Stateful hiding (Parser)

import Text.XML.Fast.Internal.DTD (doctypeDecl)
import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Types

--------------------------------------------------------------------------------
-- Document framing

-- | Before the root element: consume its @<@, or fail.
rootOpener :: P ()
rootOpener = do
    c <- peekByte
    if c /= 0x3C
        then failAt "expected the root element"
        else
            markupKind >>= \case
                MStartTag -> pure ()
                _ -> failAt "expected the root element"

-- | After the root element: the comments and PIs that may follow, then the end.
documentEnd :: P [Misc]
documentEnd = do
    epi <- miscs
    eof <|> failAt "unexpected content after the root element"
    pure epi

--------------------------------------------------------------------------------
-- Prolog

-- | Comments, PIs and whitespace outside the root element.
miscs :: P [Misc]
miscs = go []
  where
    go acc = do
        skipSpaces
        ($(string "<!--") >> comment >>= \c -> go (MiscComment c : acc))
            <|> ($(string "<?") >> instruction >>= \i -> go (MiscInstruction i : acc))
            <|> pure (reverse acc)

{- | The whole prolog. Returns it together with the environment established
by the internal subset.
-}
prolog :: P (Prolog, Env)
prolog = do
    decl <- (do $(string "<?xml"); space1; Just <$> xmlDecl) <|> pure Nothing
    before <- miscs
    env <- ask
    let standalone = (decl >>= declStandalone) == Just True
    mdt <- ($(string "<!DOCTYPE") >> Just <$> doctypeDecl standalone env) <|> pure Nothing
    case mdt of
        Nothing -> pure (Prolog decl before Nothing [], env)
        Just (dt, env') -> do
            after <- local (const env') miscs
            pure (Prolog decl before (Just dt) after, env')

-- | After @<?xml@ and whitespace.
xmlDecl :: P XmlDecl
xmlDecl = do
    expect $(string "version") "'version' in XML declaration"
    ver <- eq >> quoted (\v -> "1." `B.isPrefixOf` v && B.length v > 2 && BC.all (\c -> c >= '0' && c <= '9') (B.drop 2 v)) "version number"
    enc <- (do space1; $(string "encoding"); Just <$> (eq >> quoted validEnc "encoding name")) <|> pure Nothing
    sa <- (do space1; $(string "standalone"); eq; Just <$> quoted (\v -> v == "yes" || v == "no") "'yes' or 'no'") <|> pure Nothing
    skipSpaces
    expect $(string "?>") "'?>' at end of XML declaration"
    pure (XmlDecl ver enc (fmap (== "yes") sa))
  where
    eq = skipSpaces >> expect $(char '=') "'='" >> skipSpaces
    validEnc v = case BC.uncons v of
        Just (c, rest) -> isAlpha c && BC.all (\x -> isAlpha x || (x >= '0' && x <= '9') || x == '.' || x == '_' || x == '-') rest
        Nothing -> False
    isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
