-- | A compact, array-backed DOM.
--
-- The whole element tree is stored in a single unboxed array of 'Int's that
-- holds offsets into the input (and into a side buffer for the few strings
-- that had to be decoded). Building it allocates almost nothing on the
-- Haskell heap, so the garbage collector has nothing to traverse or copy:
-- this is the fastest way to get a navigable tree out of a large document.
--
-- Nodes are lightweight cursors ('Node'); strings are produced on access as
-- zero-copy slices. The parser performs exactly the same well-formedness
-- checks and entity processing as "Text.XML.Fast.Parser", and 'toElement'
-- converts to the ordinary DOM.
--
-- @
-- import qualified Text.XML.Fast.Compact as C
--
-- titles :: ByteString -> Either XmlError [ByteString]
-- titles input = do
--   doc <- C.parse input
--   pure (map C.textContent (C.descendantsNamed \"title\" (C.root doc)))
-- @
--
-- A 'Document' keeps the whole input buffer alive: strings are slices of it.
module Text.XML.Fast.Compact
  ( -- * Parsing
    Document
  , parse
  , parseWith
  , root
  , prolog
  , epilog
    -- * Nodes
  , Node
  , NodeKind (..)
  , kind
  , isElement
  , name
  , text
  , attributes
  , attr
    -- * Navigation
  , children
  , childElements
  , childrenNamed
  , child
  , descendants
  , descendantsNamed
  , textContent
    -- * Conversion
  , toElement
  , toNode
  , toDocument
  ) where

import Control.Monad (unless)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr, nullPtr)
import FlatParse.Stateful
  (ParserST, Result (..), ask, eof, liftST, local, runParserST, (<|>))

import Text.XML.Fast.Internal.Encoding (toUtf8)
import Text.XML.Fast.Internal.Lexer hiding (name, prolog)
import qualified Text.XML.Fast.Internal.Lexer as L
import Text.XML.Fast.Types hiding (Document (..), Node (..))
import qualified Text.XML.Fast.Types as T

--------------------------------------------------------------------------------
-- Representation
--
-- The node array holds one record per node, in document order:
--
--   element      0, nameOff, nameLen, attrCount, end,
--                (attrNameOff, attrNameLen, valueOff, valueLen) * attrCount
--                ...children follow, up to index `end`
--   text         1, off, len
--   CDATA        2, off, len
--   comment      3, off, len
--   PI           4, targetOff, targetLen, dataOff, dataLen
--
-- An offset >= 0 points into the input; an offset o < 0 points to position
-- (-o - 1) of the side buffer.

tElement, tText, tCData, tComment, tPI :: Int
tElement = 0; tText = 1; tCData = 2; tComment = 3; tPI = 4

-- | A parsed document.
data Document = Document
  { cdInput  :: B.ByteString
  , cdSide   :: B.ByteString
  , cdNodes  :: PrimArray Int
  , cdProlog :: Prolog
  , cdEpilog :: [Misc]
  }

-- | A cursor pointing at a node of a 'Document'.
data Node = Node Document Int

data NodeKind = ElementNode | TextNode | CDataNode | CommentNode | InstructionNode
  deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Parsing

parse :: B.ByteString -> Either XmlError Document
parse = parseWith defaultParseOptions

parseWith :: ParseOptions -> B.ByteString -> Either XmlError Document
parseWith opts input = case toUtf8 input of
  Left (off, msg) -> Left (XmlError off 1 (off + 1) msg)
  Right bs -> runST do
    b <- newBuilder bs
    r <- runParserST (document b) (initialEnv opts) 0 bs
    case r of
      OK (pro, epi) _ _ -> Right <$> finish b pro epi
      Err (PErr pos msg) -> pure (Left (mkError bs (B.length bs - pos) msg))
      Fail -> pure (Left (mkError bs 0 "malformed document"))

type PS s = ParserST s Env PErr

document :: Builder s -> PS s (Prolog, [Misc])
document b = do
  (pro, env) <- prolog'
  local (const env) do
    c <- peekByte
    if c /= 0x3C then (failAt "expected the root element") else do
      markupKind >>= \case
        MStartTag -> pure ()
        _ -> (failAt "expected the root element")
      element b
      epi <- miscs
      eof <|> (failAt "unexpected content after the root element")
      pure (pro, epi)
  where prolog' = L.prolog

-- | After @<@.
element :: Builder s -> PS s ()
element b = do
  n <- L.name
  as <- (startTagRest n)
  i <- liftST (openElement b n as)
  empty <- wasEmptyTag
  unless empty do
    content b False
    (endTag n)
  liftST (closeElement b i)

-- | Same structure as the content loop of "Text.XML.Fast.Parser", writing
-- records instead of building nodes.
content :: Builder s -> Bool -> PS s ()
content b inEnt = go []
  where
    go chunks = do
      t <- charData
      let !chunks' = if B.null t then chunks else t : chunks
      c <- peekByte
      case c of
        0x3C -> do
          liftST case chunks of
            [] -> emitText b t
            _  -> flushChunks b chunks'
          markupKind >>= \case
            MStartTag -> element b >> go []
            MEndTag
              | inEnt -> (failAt "end tag without matching start tag in entity replacement text")
              | otherwise -> pure ()
            MComment -> do
              x <- comment
              liftST (emitString b tComment x)
              go []
            MCData -> do
              x <- cdataSection
              liftST (emitString b tCData x)
              go []
            MPI -> do
              i <- instruction
              liftST (emitPI b i)
              go []
        0x26 -> reference >>= \case
          RefChar bs -> go (bs : chunks')
          RefEntity n -> case predefined n of
            Just bs -> go (bs : chunks')
            Nothing -> do
              (txt, simple) <- (lookupGeneral n)
              if simple
                then (countExpansion (B.length txt)) >> go (txt : chunks')
                else do
                  liftST (flushChunks b chunks')
                  (env', cnt) <- (enterEntity n txt)
                  r <- liftST (runParserST (content b True <* entityEnd) env' cnt txt)
                  (entityResult n r)
                  go []
        0x0D -> do
          skipUnsafe 1
          inEntity <- envInEntity <$> ask
          if inEntity
            then go ("\r" : chunks')
            else do
              n <- peekByte
              if n == 0x0A then skipUnsafe 1 else pure ()
              go ("\n" : chunks')
        -1 | inEnt -> liftST (flushChunks b chunks')
           | otherwise -> (failAt "unexpected end of input: unclosed element")
        _ -> (failAt "illegal character in content")

--------------------------------------------------------------------------------
-- Builder

data Builder s = Builder
  { bNodes :: MutVar s (MutablePrimArray s Int)
  , bSide  :: MutVar s (MutableByteArray s)
  , bState :: MutablePrimArray s Int
    -- ^ 0: node words used, 1: index of a text record that may be extended
    -- (or -1), 2: side buffer bytes used
  , bInput :: B.ByteString
  , bBase  :: Int
    -- ^ address of the input buffer
  }

newBuilder :: B.ByteString -> ST s (Builder s)
newBuilder bs = do
  -- about one word per four input bytes fits typical markup without a resize
  nodes <- newPrimArray (max 64 (B.length bs `div` 4))
  side <- newByteArray 256
  st <- newPrimArray 3
  writePrimArray st 0 0
  writePrimArray st 1 (-1)
  writePrimArray st 2 0
  nv <- newMutVar nodes
  sv <- newMutVar side
  let BI.BS fp _ = bs
  pure (Builder nv sv st bs (unsafeForeignPtrToPtr fp `minusPtr` nullPtr))

-- | Reserve @k@ words; returns the array and the index of the first one.
reserve :: Builder s -> Int -> ST s (MutablePrimArray s Int, Int)
reserve b k = do
  arr <- readMutVar (bNodes b)
  used <- readPrimArray (bState b) 0
  cap <- getSizeofMutablePrimArray arr
  arr' <- if used + k <= cap then pure arr else do
    a <- resizeMutablePrimArray arr (max (used + k) (2 * cap))
    writeMutVar (bNodes b) a
    pure a
  writePrimArray (bState b) 0 (used + k)
  pure (arr', used)
{-# INLINE reserve #-}

-- | The offset of a string: its position in the input if it is a slice of
-- it, otherwise a copy in the side buffer.
strRef :: Builder s -> B.ByteString -> ST s Int
strRef b (BI.BS fp len)
  | len == 0 = pure 0
  | p >= bBase b && p + len <= bBase b + B.length (bInput b) = pure (p - bBase b)
  | otherwise = do
      side <- readMutVar (bSide b)
      used <- readPrimArray (bState b) 2
      cap <- getSizeofMutableByteArray side
      side' <- if used + len <= cap then pure side else do
        s' <- resizeMutableByteArray side (max (used + len) (2 * cap))
        writeMutVar (bSide b) s'
        pure s'
      unsafeIOToST $ withForeignPtr fp \ptr -> unsafeSTToIO (copyPtrToMutableByteArray side' used ptr len)
      writePrimArray (bState b) 2 (used + len)
      pure (negate used - 1)
  where
    p = unsafeForeignPtrToPtr fp `minusPtr` nullPtr

-- | Read back a string (used only when merging text records).
readString :: Builder s -> Int -> Int -> ST s B.ByteString
readString b off len
  | off >= 0 = pure (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
  | otherwise = do
      side <- readMutVar (bSide b)
      unsafeIOToST $ BI.create len \ptr -> unsafeSTToIO (copyMutableByteArrayToPtr ptr side (negate off - 1) len)

emitText :: Builder s -> B.ByteString -> ST s ()
emitText b t
  | B.null t = pure ()
  | otherwise = do
      prev <- readPrimArray (bState b) 1
      if prev >= 0
        then do
          -- character data directly after character data (around an entity
          -- expansion): extend the previous text record
          arr <- readMutVar (bNodes b)
          off <- readPrimArray arr (prev + 1)
          len <- readPrimArray arr (prev + 2)
          old <- readString b off len
          off' <- strRef b (old <> t)
          arr' <- readMutVar (bNodes b)
          writePrimArray arr' (prev + 1) off'
          writePrimArray arr' (prev + 2) (len + B.length t)
        else do
          off <- strRef b t
          (arr, i) <- reserve b 3
          writePrimArray arr i tText
          writePrimArray arr (i + 1) off
          writePrimArray arr (i + 2) (B.length t)
          writePrimArray (bState b) 1 i
{-# INLINE emitText #-}

flushChunks :: Builder s -> [B.ByteString] -> ST s ()
flushChunks b = \case
  [] -> pure ()
  [t] -> emitText b t
  ts -> emitText b (B.concat (reverse ts))

noText :: Builder s -> ST s ()
noText b = writePrimArray (bState b) 1 (-1)
{-# INLINE noText #-}

emitString :: Builder s -> Int -> B.ByteString -> ST s ()
emitString b tag s = do
  off <- strRef b s
  (arr, i) <- reserve b 3
  writePrimArray arr i tag
  writePrimArray arr (i + 1) off
  writePrimArray arr (i + 2) (B.length s)
  noText b

emitPI :: Builder s -> Instruction -> ST s ()
emitPI b (Instruction t d) = do
  o1 <- strRef b t
  o2 <- strRef b d
  (arr, i) <- reserve b 5
  writePrimArray arr i tPI
  writePrimArray arr (i + 1) o1
  writePrimArray arr (i + 2) (B.length t)
  writePrimArray arr (i + 3) o2
  writePrimArray arr (i + 4) (B.length d)
  noText b

openElement :: Builder s -> B.ByteString -> [Attribute] -> ST s Int
openElement b n as = do
  no <- strRef b n
  let k = length as
  (arr0, i) <- reserve b (5 + 4 * k)
  writePrimArray arr0 i tElement
  writePrimArray arr0 (i + 1) no
  writePrimArray arr0 (i + 2) (B.length n)
  writePrimArray arr0 (i + 3) k
  let go _ [] = pure ()
      go j (Attribute an av : rest) = do
        ao <- strRef b an
        vo <- strRef b av
        arr <- readMutVar (bNodes b)
        writePrimArray arr j ao
        writePrimArray arr (j + 1) (B.length an)
        writePrimArray arr (j + 2) vo
        writePrimArray arr (j + 3) (B.length av)
        go (j + 4) rest
  go (i + 5) as
  noText b
  pure i
{-# INLINE openElement #-}

closeElement :: Builder s -> Int -> ST s ()
closeElement b i = do
  used <- readPrimArray (bState b) 0
  arr <- readMutVar (bNodes b)
  writePrimArray arr (i + 4) used
  noText b
{-# INLINE closeElement #-}

finish :: Builder s -> Prolog -> [Misc] -> ST s Document
finish b pro epi = do
  arr <- readMutVar (bNodes b)
  used <- readPrimArray (bState b) 0
  shrinkMutablePrimArray arr used
  nodes <- unsafeFreezePrimArray arr
  sideLen <- readPrimArray (bState b) 2
  side <- if sideLen == 0 then pure B.empty else do
    mba <- readMutVar (bSide b)
    unsafeIOToST $ BI.create sideLen \ptr -> unsafeSTToIO (copyMutableByteArrayToPtr ptr mba 0 sideLen)
  pure (Document (bInput b) side nodes pro epi)

--------------------------------------------------------------------------------
-- Access

root :: Document -> Node
root d = Node d 0

prolog :: Document -> Prolog
prolog = cdProlog

-- | Comments and processing instructions after the root element.
epilog :: Document -> [Misc]
epilog = cdEpilog

at :: Document -> Int -> Int
at d = indexPrimArray (cdNodes d)
{-# INLINE at #-}

str :: Document -> Int -> Int -> B.ByteString
str d off len
  | off >= 0 = BU.unsafeTake len (BU.unsafeDrop off (cdInput d))
  | otherwise = BU.unsafeTake len (BU.unsafeDrop (negate off - 1) (cdSide d))
{-# INLINE str #-}

kind :: Node -> NodeKind
kind (Node d i) = case at d i of
  0 -> ElementNode
  1 -> TextNode
  2 -> CDataNode
  3 -> CommentNode
  _ -> InstructionNode

isElement :: Node -> Bool
isElement (Node d i) = at d i == tElement
{-# INLINE isElement #-}

-- | The name of an element, or the target of a processing instruction;
-- empty for other nodes.
name :: Node -> B.ByteString
name (Node d i)
  | t == tElement || t == tPI = str d (at d (i + 1)) (at d (i + 2))
  | otherwise = B.empty
  where t = at d i

-- | The content of a text, CDATA or comment node, or the data of a
-- processing instruction; empty for elements (see 'textContent').
text :: Node -> B.ByteString
text (Node d i)
  | t == tElement = B.empty
  | t == tPI = str d (at d (i + 3)) (at d (i + 4))
  | otherwise = str d (at d (i + 1)) (at d (i + 2))
  where t = at d i

attributes :: Node -> [Attribute]
attributes (Node d i)
  | at d i /= tElement = []
  | otherwise = [ Attribute (str d (at d j) (at d (j + 1))) (str d (at d (j + 2)) (at d (j + 3)))
                | k <- [0 .. at d (i + 3) - 1], let j = i + 5 + 4 * k ]

attr :: B.ByteString -> Node -> Maybe B.ByteString
attr n (Node d i)
  | at d i /= tElement = Nothing
  | otherwise = go 0
  where
    count = at d (i + 3)
    go k | k >= count = Nothing
         | otherwise =
             let j = i + 5 + 4 * k
             in if at d (j + 1) == B.length n && str d (at d j) (at d (j + 1)) == n
                  then Just (str d (at d (j + 2)) (at d (j + 3)))
                  else go (k + 1)

-- | Index of the record after this node's subtree.
next :: Document -> Int -> Int
next d i = case at d i of
  0 -> at d (i + 4)
  4 -> i + 5
  _ -> i + 3
{-# INLINE next #-}

-- | All child nodes.
children :: Node -> [Node]
children (Node d i)
  | at d i /= tElement = []
  | otherwise = go (i + 5 + 4 * at d (i + 3))
  where
    end = at d (i + 4)
    go j | j >= end = []
         | otherwise = Node d j : go (next d j)

childElements :: Node -> [Node]
childElements = filter isElement . children
{-# INLINE childElements #-}

childrenNamed :: B.ByteString -> Node -> [Node]
childrenNamed n = filter (\c -> isElement c && name c == n) . children

child :: B.ByteString -> Node -> Maybe Node
child n e = case childrenNamed n e of
  (c : _) -> Just c
  [] -> Nothing

-- | All descendant elements in document order (excluding the node itself).
-- A linear scan of the node array.
descendants :: Node -> [Node]
descendants (Node d i)
  | at d i /= tElement = []
  | otherwise = go (i + 5 + 4 * at d (i + 3))
  where
    end = at d (i + 4)
    go j | j >= end = []
         | at d j == tElement = Node d j : go (j + 5 + 4 * at d (j + 3))
         | otherwise = go (next d j)

descendantsNamed :: B.ByteString -> Node -> [Node]
descendantsNamed n = filter ((== n) . name) . descendants

-- | Concatenated text and CDATA of all descendants.
textContent :: Node -> B.ByteString
textContent nd@(Node d i)
  | at d i /= tElement = text nd
  | otherwise = B.concat (go (i + 5 + 4 * at d (i + 3)))
  where
    end = at d (i + 4)
    go j | j >= end = []
         | t == tText || t == tCData = str d (at d (j + 1)) (at d (j + 2)) : go (j + 3)
         | t == tElement = go (j + 5 + 4 * at d (j + 3))
         | otherwise = go (next d j)
      where t = at d j

-- | Convert to the ordinary DOM. Only valid for element nodes.
toElement :: Node -> Element
toElement nd = Element (name nd) (attributes nd) (map toNode (children nd))

toNode :: Node -> T.Node
toNode nd = case kind nd of
  ElementNode -> T.NodeElement (toElement nd)
  TextNode -> T.NodeText (text nd)
  CDataNode -> T.NodeCData (text nd)
  CommentNode -> T.NodeComment (text nd)
  InstructionNode -> T.NodeInstruction (Instruction (name nd) (text nd))

toDocument :: Document -> T.Document
toDocument d = T.Document (cdProlog d) (toElement (root d)) (cdEpilog d)
