{- | The tokenizer of the HTML standard: it splits any input at all, however
malformed, into tags, text and comments. There are no errors.

@
import Text.HTML.Fast.Tokenizer

links :: ByteString -> [ByteString]
links page = [attrValue a | StartTag "a" as _ \<- tokenize page, a \<- as, attrName a == "href"]
@

Tokens are not a tree: end tags can be missing or misplaced, as they are in
the input.

Strings are UTF-8. As in "Text.XML.Fast#memory", they are slices of the
input where nothing in them had to change, and keep all of it in memory: use
'Data.ByteString.copy' on those you keep for long.
-}
module Text.HTML.Fast.Tokenizer (
    Token (..),
    DoctypeToken (..),
    Attribute (..),
    tokenize,

    -- * One token at a time
    -- $steps
    nextToken,
    Mode (..),
    modeAfter,
    preprocess,
) where

import Control.DeepSeq (NFData)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe qualified as BU
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text.Encoding qualified as TE
import FlatParse.Stateful (ParserT, Result (..), runParser)
import GHC.Generics (Generic)

import Text.HTML.Fast.Internal.Lexer
import Text.XML.Fast.Types (Attribute (..))

data Token
    = {- | Name, attributes, and whether the tag is marked as self-closing with a
      @/@ at its end, which only makes a difference in @svg@ and @math@. The
      names of the tag and the attributes are in lower case. Of attributes
      with the same name, only the first is there.
      -}
      StartTag !B.ByteString ![Attribute] !Bool
    | -- | Attributes of an end tag mean nothing, and are left out.
      EndTag !B.ByteString
    | -- | Never empty, and never next to another 'Text'.
      Text !B.ByteString
    | Comment !B.ByteString
    | {- | @\<?target data>@, a recent addition to HTML. Older browsers
      read it as a comment, as @\<?xml ...?>@ still is.
      -}
      Instruction !B.ByteString !B.ByteString
    | Doctype !DoctypeToken
    deriving (Eq, Show, Generic, NFData)

{- | The tokens of a page, produced lazily. The input can be any bytes: see
'preprocess'.

How HTML reads what follows a start tag depends on what the tag does to the
tree, which is not known here. This goes by the name of the tag alone
('modeAfter'), which is right for nearly all pages, but not where a browser
ignores the tag, as it does a @style@ in a @frameset@, or where it is in @svg@
or @math@: the content of a @title@, @style@ or @script@ there is taken for
that of the HTML element, and a CDATA section for a comment. @noscript@ is
read as if scripting is off.
-}
tokenize :: B.ByteString -> [Token]
tokenize = go Markup . preprocess
  where
    go mode s = case runParser (some' 8 mode []) () 0 s of
        OK (Chunk ts (Just mode')) _ rest -> prepend ts (go mode' rest)
        OK (Chunk ts Nothing) _ _ -> reverse ts
        _ -> []
    -- a few tokens at a time, as it takes time to start the parser
    some' :: Int -> Mode -> [Token] -> ParserT st r e Chunk
    some' 0 mode ts = pure (Chunk ts (Just mode))
    some' n mode ts =
        tokenWith mode (pure (Chunk ts Nothing)) \t ->
            let !mode' = next mode t in some' (n - 1) mode' (t : ts)
    -- lazy in the second list, unlike foldl', so that the tokens stream
    prepend [] later = later
    prepend (t : ts) later = prepend ts (t : later)
    next mode = \case
        StartTag n _ _ -> modeAfter n
        EndTag _ -> Markup
        _ -> mode

-- | Tokens, the last one first, and how to go on if this is not all.
data Chunk = Chunk ![Token] !(Maybe Mode)

{- $steps
For a parser that builds a tree, and so knows how to read what comes next.
-}

{- | How to read the input after the start tag of this HTML element, if it
became part of the tree.
-}
modeAfter :: B.ByteString -> Mode
modeAfter n = case n of
    "title" -> EscapableText (Just n)
    "textarea" -> EscapableText (Just n)
    "style" -> RawText (Just n)
    "xmp" -> RawText (Just n)
    "iframe" -> RawText (Just n)
    "noembed" -> RawText (Just n)
    "noframes" -> RawText (Just n)
    "script" -> ScriptText (Just n)
    "plaintext" -> PlainText
    _ -> Markup

{- | Make the input fit for 'nextToken', as the standard says: without a byte
order mark, with U+FFFD for what is not UTF-8, and with each CR or CR LF as
LF. Input that needs no change is not copied.
-}
preprocess :: B.ByteString -> B.ByteString
preprocess = newlines . utf8 . dropBom
  where
    dropBom s = fromMaybe s (B.stripPrefix "\xEF\xBB\xBF" s)
    utf8 s = if B.isValidUtf8 s then s else TE.encodeUtf8 (TE.decodeUtf8Lenient s)
    newlines s
        | B.elem 0x0D s = fst (B.unfoldrN (B.length s) (nextByte s) 0)
        | otherwise = s
    nextByte s i
        | i >= B.length s = Nothing
        | w /= 0x0D = Just (w, i + 1)
        | "\n" `B.isPrefixOf` BU.unsafeDrop (i + 1) s = Just (0x0A, i + 2)
        | otherwise = Just (0x0A, i + 1)
      where
        w = BU.unsafeIndex s i

{- | The next token and the input after it, or 'Nothing' at the end of the
input. A tag that the input ends in is dropped.

After the end tag of an 'EscapableText', 'RawText' or 'ScriptText', go on
with 'Markup'.
-}
nextToken :: Mode -> B.ByteString -> Maybe (Token, B.ByteString)
nextToken mode s = case runParser (token mode) () 0 s of
    OK (Just !t) _ rest -> Just (t, rest)
    _ -> Nothing

token :: Mode -> ParserT st r e (Maybe Token)
token mode = tokenWith mode (pure Nothing) (pure . Just)

-- | How to go on at the end of the input, and with a token.
tokenWith :: Mode -> ParserT st r e a -> (Token -> ParserT st r e a) -> ParserT st r e a
tokenWith mode end next =
    lexeme mode >>= \case
        StartOf n ->
            attributesWith (\as a v -> let !x = Attribute (rawName a) (rawValue v) in pure (x : as)) [] >>= \case
                Attributes as closing -> next $! StartTag (rawName n) (withoutRepeats (reverse as)) closing
                Unfinished -> end
        EndOf n ->
            attributesWith (\_ _ _ -> pure ()) () >>= \case
                Attributes _ _ -> next $! EndTag (rawName n)
                Unfinished -> end
        Characters t -> next (Text t)
        CommentOf t -> next (Comment t)
        InstructionOf t x -> next (Instruction t x)
        DoctypeOf d -> next (Doctype d)
        InputEnd -> end
{-# INLINE tokenWith #-}

-- | Only the first of the attributes with the same name.
withoutRepeats :: [Attribute] -> [Attribute]
withoutRepeats = \case
    [] -> []
    [a] -> [a]
    as
        | null (drop 12 as) -> pairwise as
        | otherwise -> throughSet S.empty as
  where
    pairwise [] = []
    pairwise (a : as) = a : pairwise (filter ((/= attrName a) . attrName) as)
    -- so that a tag with very many attributes takes no quadratic time
    throughSet _ [] = []
    throughSet seen (a : as)
        | attrName a `S.member` seen = throughSet seen as
        | otherwise = a : throughSet (S.insert (attrName a) seen) as
