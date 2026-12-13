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
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Word (Word8)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Primitive.ByteArray
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr, nullPtr)
import GHC.Exts (Int (I#), int2Addr#)
import FlatParse.Stateful
  (ParserST, Result (..), ask, eof, liftST, local, runParserST, (<|>))

import Text.XML.Fast.Internal.Encoding (toUtf8)
import Text.XML.Fast.Internal.Prim (matchEndName)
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

-- | The root element, after @<@.
element :: Builder s -> PS s ()
element b = do
  i <- startElement b (-1)
  empty <- wasEmptyTag
  unless empty do
    content b False i
    endName b i
  liftST (closeElement b i)

-- | Parse a start tag after @<@ and write its record; returns its index.
-- Attributes go straight into the array as they are parsed. Until the
-- element is closed, its @end@ slot holds the index of its parent.
startElement :: Builder s -> Int -> PS s Int
startElement b parent = do
  n <- L.name
  env <- ask
  if M.null (envAttLists env)
    then do
      i <- liftST (openElement b n [] parent)
      startTagWith (\an av -> liftST (addAttr b i an av)) (checkAttrs b i)
      pure i
    else do
      -- DTD attribute defaults and normalisation: the list-based path
      as <- startTagRest n
      liftST (openElement b n as parent)
{-# INLINE startElement #-}

-- | After @</@: the end tag of the open element @i@. A name stored as a
-- slice of the input is compared in place; anything else (a mismatch, or a
-- name from decoded entity text) goes through 'endTag', which also produces
-- the error message.
endName :: Builder s -> Int -> PS s ()
endName b i = do
  off <- liftST (readMutVar (bNodes b) >>= \arr -> readPrimArray arr (i + 1))
  len <- liftST (readMutVar (bNodes b) >>= \arr -> readPrimArray arr (i + 2))
  if off < 0 then slow off len else do
    let !(I# a) = bBase b + off
        !(I# l) = len
    ok <- matchEndName (int2Addr# a) l
    if ok then endTagTail else slow off len
  where
    slow off len = do
      n <- liftST (stored b off len)
      endTag n
{-# INLINE endName #-}

-- | Same structure as the content loop of "Text.XML.Fast.Parser", writing
-- records instead of building nodes. Character data is appended to the
-- current text record as it is found (see 'textBS'), so text is merged across
-- references and entity expansions without intermediate lists.
--
-- Nested elements do not recurse: the loop carries the index of the
-- innermost open element and returns at the end tag of @base@.
content :: Builder s -> Bool -> Int -> PS s ()
content b inEnt base = go base
  where
    go !cur = do
      t <- charData
      liftST (textBS b t)
      c <- peekByte
      case c of
        0x3C -> markupKind >>= \case
          MStartTag -> do
            i <- startElement b cur
            empty <- wasEmptyTag
            if empty then liftST (closeElement b i) >> go cur else go i
          MEndTag
            | cur /= base -> do
                endName b cur
                parent <- liftST do
                  arr <- readMutVar (bNodes b)
                  readPrimArray arr (cur + 4)
                liftST (closeElement b cur)
                go parent
            | inEnt -> failAt "end tag without matching start tag in entity replacement text"
            | otherwise -> pure ()
          MComment -> do
            x <- comment
            liftST (emitString b tComment x)
            go cur
          MCData -> do
            x <- cdataSection
            liftST (emitString b tCData x)
            go cur
          MPI -> do
            i <- instruction
            liftST (emitPI b i)
            go cur
        0x26 -> reference >>= \case
          RefCode code -> liftST (textCode b code) >> go cur
          RefEntity n -> do
            (txt, simple) <- lookupGeneral n
            if simple
              then countExpansion (B.length txt) >> liftST (textBS b txt) >> go cur
              else do
                (env', cnt) <- enterEntity n txt
                r <- liftST (runParserST (content b True cur <* entityEnd) env' cnt txt)
                entityResult n r
                go cur
        0x0D -> do
          skipUnsafe 1
          inEntity <- envInEntity <$> ask
          if inEntity
            then liftST (textCode b 0x0D) >> go cur
            else do
              n <- peekByte
              if n == 0x0A then skipUnsafe 1 else pure ()
              liftST (textCode b 0x0A)
              go cur
        -1 | inEnt && cur == base -> pure ()
           | otherwise -> failAt "unexpected end of input: unclosed element"
        _ -> failAt "illegal character in content"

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

-- | Make sure the side buffer can hold @need@ bytes.
ensureSide :: Builder s -> Int -> ST s (MutableByteArray s)
ensureSide b need = do
  side <- readMutVar (bSide b)
  cap <- getSizeofMutableByteArray side
  if need <= cap then pure side else do
    s' <- resizeMutableByteArray side (max need (2 * cap))
    writeMutVar (bSide b) s'
    pure s'
{-# INLINE ensureSide #-}

-- | Copy bytes from a 'B.ByteString' into the side buffer.
copyIn :: MutableByteArray s -> Int -> B.ByteString -> ST s ()
copyIn side pos (BI.BS fp len) =
  unsafeIOToST $ withForeignPtr fp \ptr -> unsafeSTToIO (copyPtrToMutableByteArray side pos ptr len)

-- | Reserve @k@ bytes at the end of the current text run: opens a text
-- record if there is none, and moves the current one to the end of the side
-- buffer if it is not there yet (this happens once per text node). Returns
-- the side buffer position to write the @k@ bytes at.
sideRun :: Builder s -> Int -> ST s Int
sideRun b k = do
  prev <- readPrimArray (bState b) 1
  used <- readPrimArray (bState b) 2
  if prev < 0
    then do
      _ <- ensureSide b (used + k)
      (arr, i) <- reserve b 3
      writePrimArray arr i tText
      writePrimArray arr (i + 1) (negate used - 1)
      writePrimArray arr (i + 2) k
      writePrimArray (bState b) 1 i
      writePrimArray (bState b) 2 (used + k)
      pure used
    else do
      arr <- readMutVar (bNodes b)
      off <- readPrimArray arr (prev + 1)
      len <- readPrimArray arr (prev + 2)
      if off < 0 && negate off - 1 + len == used
        then do
          _ <- ensureSide b (used + k)
          writePrimArray arr (prev + 2) (len + k)
          writePrimArray (bState b) 2 (used + k)
          pure used
        else do
          side <- ensureSide b (used + len + k)
          if off >= 0
            then copyIn side used (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
            else copyMutableByteArray side used side (negate off - 1) len
          writePrimArray arr (prev + 1) (negate used - 1)
          writePrimArray arr (prev + 2) (len + k)
          writePrimArray (bState b) 2 (used + len + k)
          pure (used + len)

-- | Append character data: a slice of the input stays a zero-copy reference
-- as long as it is the whole text node.
textBS :: Builder s -> B.ByteString -> ST s ()
textBS b t@(BI.BS fp len)
  | len == 0 = pure ()
  | otherwise = do
      prev <- readPrimArray (bState b) 1
      let p = (unsafeForeignPtrToPtr fp `minusPtr` nullPtr) - bBase b
          inInput = p >= 0 && p + len <= B.length (bInput b)
      if prev < 0 && inInput
        then do
          (arr, i) <- reserve b 3
          writePrimArray arr i tText
          writePrimArray arr (i + 1) p
          writePrimArray arr (i + 2) len
          writePrimArray (bState b) 1 i
        else do
          pos <- sideRun b len
          side <- readMutVar (bSide b)
          copyIn side pos t
{-# INLINE textBS #-}

-- | Append one character, UTF-8 encoded.
textCode :: Builder s -> Int -> ST s ()
textCode b c = do
  let n = utf8Length c
  pos <- sideRun b n
  side <- readMutVar (bSide b)
  let w i x = writeByteArray side (pos + i) (fromIntegral x :: Word8)
  case n of
    1 -> w 0 c
    2 -> w 0 (0xC0 .|. shiftR c 6) >> w 1 (0x80 .|. c .&. 0x3F)
    3 -> w 0 (0xE0 .|. shiftR c 12) >> w 1 (0x80 .|. shiftR c 6 .&. 0x3F) >> w 2 (0x80 .|. c .&. 0x3F)
    _ -> w 0 (0xF0 .|. shiftR c 18) >> w 1 (0x80 .|. shiftR c 12 .&. 0x3F)
           >> w 2 (0x80 .|. shiftR c 6 .&. 0x3F) >> w 3 (0x80 .|. c .&. 0x3F)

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

openElement :: Builder s -> B.ByteString -> [Attribute] -> Int -> ST s Int
openElement b n as parent = do
  no <- strRef b n
  let k = length as
  (arr0, i) <- reserve b (5 + 4 * k)
  writePrimArray arr0 i tElement
  writePrimArray arr0 (i + 1) no
  writePrimArray arr0 (i + 2) (B.length n)
  writePrimArray arr0 (i + 3) k
  writePrimArray arr0 (i + 4) parent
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

-- | Append an attribute to element @i@, which must be the last record.
addAttr :: Builder s -> Int -> B.ByteString -> B.ByteString -> ST s ()
addAttr b i an av = do
  ao <- strRef b an
  vo <- strRef b av
  (arr, j) <- reserve b 4
  writePrimArray arr j ao
  writePrimArray arr (j + 1) (B.length an)
  writePrimArray arr (j + 2) vo
  writePrimArray arr (j + 3) (B.length av)
  k <- readPrimArray arr (i + 3)
  writePrimArray arr (i + 3) (k + 1)
{-# INLINE addAttr #-}

-- | Reject duplicate attribute names of element @i@, reporting the same
-- name as 'startTagRest' would.
checkAttrs :: Builder s -> Int -> PS s ()
checkAttrs b i = do
  r <- liftST do
    arr <- readMutVar (bNodes b)
    k <- readPrimArray arr (i + 3)
    if k < 2 then pure Nothing
      else if k <= 12
        then do
          -- the first attribute that has a later duplicate
          let outer a
                | a >= k - 1 = pure Nothing
                | otherwise = do
                    !o1 <- readPrimArray arr (i + 5 + 4 * a)
                    !l1 <- readPrimArray arr (i + 6 + 4 * a)
                    let inner c
                          | c >= k = outer (a + 1)
                          | otherwise = do
                              !o2 <- readPrimArray arr (i + 5 + 4 * c)
                              !l2 <- readPrimArray arr (i + 6 + 4 * c)
                              same <- if l1 /= l2 then pure False else sameBytes b o1 o2 l1
                              if same then Just <$> stored b o1 l1 else inner (c + 1)
                    inner (a + 1)
          outer 0
        else do
          ns <- mapM (\a -> do
                        o <- readPrimArray arr (i + 5 + 4 * a)
                        l <- readPrimArray arr (i + 6 + 4 * a)
                        stored b o l) [0 .. k - 1]
          pure (firstRepeat ns)
  case r of
    Nothing -> pure ()
    Just d -> failAt ("duplicate attribute '" ++ map (toEnum . fromIntegral) (B.unpack d) ++ "'")
  where
    firstRepeat = goS Set.empty
    goS _ [] = Nothing
    goS s (n : rest) | Set.member n s = Just n
                     | otherwise = goS (Set.insert n s) rest

-- | Byte @j@ of a stored string.
byteAt :: Builder s -> Int -> Int -> ST s Word8
byteAt b off j
  | off >= 0 = pure (BU.unsafeIndex (bInput b) (off + j))
  | otherwise = do
      side <- readMutVar (bSide b)
      readByteArray side (negate off - 1 + j)
{-# INLINE byteAt #-}

-- | Whether two stored strings of length @len@ are equal.
sameBytes :: Builder s -> Int -> Int -> Int -> ST s Bool
sameBytes b o1 o2 len = go 0
  where
    go j | j >= len = pure True
         | otherwise = do
             x <- byteAt b o1 j
             y <- byteAt b o2 j
             if x == y then go (j + 1) else pure False

-- | A stored string as a 'B.ByteString' (a copy if it is in the side
-- buffer, which can still move).
stored :: Builder s -> Int -> Int -> ST s B.ByteString
stored b off len
  | off >= 0 = pure (BU.unsafeTake len (BU.unsafeDrop off (bInput b)))
  | otherwise = do
      side <- readMutVar (bSide b)
      unsafeIOToST $ BI.create len \ptr ->
        unsafeSTToIO (copyMutableByteArrayToPtr ptr side (negate off - 1) len)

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
