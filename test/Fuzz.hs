{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

{- | Out-of-bounds read detection. Every input is placed so that it ends
exactly where an unreadable page begins: a parser that reads even one byte
past the end of its input crashes the test instead of silently reading
whatever follows. GHC has no AddressSanitizer; this is the cheap
equivalent for reads off the end, the likely mistake in a parser.

The inputs are the W3C conformance files, cut at many lengths (every
length for small files) and with bytes overwritten at random, run through
the DOM parser, the compact DOM (including decoding all of its text) and
the SAX fold.
-}
module Fuzz (fuzzTests) where

import Control.DeepSeq (rnf)
import Control.Exception (bracket, evaluate)
import Control.Monad (filterM, forM_, when)
import Data.Bits (shiftR, xor)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe qualified as BU
import Data.List (isSuffixOf, sort)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.SAX qualified as SAX

#if defined(mingw32_HOST_OS) || defined(wasm32_HOST_ARCH)
-- no guard pages: Windows needs VirtualProtect, and WASI has no memory protection

fuzzTests :: IO TestTree
fuzzTests = pure (testGroup "guard page" [])

#else

foreign import capi unsafe "sys/mman.h mmap"
  c_mmap :: Ptr () -> CSize -> CInt -> CInt -> CInt -> CInt -> IO (Ptr ())
foreign import capi unsafe "sys/mman.h mprotect"
  c_mprotect :: Ptr () -> CSize -> CInt -> IO CInt
foreign import capi unsafe "sys/mman.h munmap"
  c_munmap :: Ptr () -> CSize -> IO CInt
foreign import capi unsafe "unistd.h getpagesize"
  c_getpagesize :: IO CInt
foreign import capi "sys/mman.h value PROT_NONE" protNone :: CInt
foreign import capi "sys/mman.h value PROT_READ" protRead :: CInt
foreign import capi "sys/mman.h value PROT_WRITE" protWrite :: CInt
foreign import capi "sys/mman.h value MAP_PRIVATE" mapPrivate :: CInt
foreign import capi "sys/mman.h value MAP_ANONYMOUS" mapAnonymous :: CInt

-- | Run an action with a buffer of @n@ bytes followed by an unreadable page.
-- The action gets the address of the guard page; data placed to end there
-- has nothing readable after it.
withGuard :: Int -> (Ptr Word8 -> IO a) -> IO a
withGuard n act = do
  ps <- fromIntegral <$> c_getpagesize
  let pages = (n + ps - 1) `div` ps + 1
      size = fromIntegral (pages * ps)
      guardOffset = (pages - 1) * ps -- the last page
  bracket
    (do p <- c_mmap nullPtr size (protRead + protWrite) (mapPrivate + mapAnonymous) (-1) 0
        when (p == nullPtr `plusPtr` (-1)) (fail "mmap failed")
        r <- c_mprotect (p `plusPtr` guardOffset) (fromIntegral ps) protNone
        when (r /= 0) (fail "mprotect failed")
        pure p)
    (\p -> c_munmap p size)
    (\p -> act (castPtr p `plusPtr` guardOffset))

-- | Parse the bytes as an input that ends right at the guard page, with all
-- three front ends, and check that the two DOMs agree. Everything is forced
-- before the buffer goes away, and nothing that could point into it is
-- returned. The label names the input in failure messages. An input that
-- takes more than ten seconds fails as a probable loop (see the timeout in
-- Main for when a loop can be interrupted).
parseAtGuard :: Ptr Word8 -> String -> B.ByteString -> IO ()
parseAtGuard guard label bs =
  timeout 10_000_000 (checkAtGuard guard label bs)
    >>= maybe (assertFailure (label ++ ": did not finish in 10 seconds (a loop?)")) pure

checkAtGuard :: Ptr Word8 -> String -> B.ByteString -> IO ()
checkAtGuard guard label bs = do
  let n = B.length bs
      dst = guard `plusPtr` negate n
  BU.unsafeUseAsCString bs \src -> copyBytes dst (castPtr src) n
  input <- BU.unsafePackCStringLen (castPtr dst, n)
  let dom = parse input
      compact = C.parse input
  evaluate (rnf dom)
  forceCompact compact
  sax <- forceSax input
  let children1 = SAX.foldElements (\d _ -> d == 1) (\k e -> k + B.length (elementName e)) 0 input
  evaluate (rnf (either (Left . show) Right children1))
  case (dom, compact) of
    (Right a, Right b) -> when (C.toDocument b /= a) (failure "compact DOM differs")
    (Left _, Right _) -> failure "compact DOM accepted what the DOM rejected"
    (Right _, Left _) -> failure "compact DOM rejected what the DOM accepted"
    _ -> pure ()
  case (dom, sax) of
    (Left e, Left e') -> when (e /= e') (failure ("SAX error differs: " ++ show e' ++ " vs " ++ show e))
    (Right _, Left e) -> failure ("SAX rejected what the DOM accepted: " ++ show e)
    (Left _, Right _) -> failure "SAX accepted what the DOM rejected"
    (Right d, Right n) ->
      when (n /= B.length (textContent (docRoot d))) (failure "SAX text differs from the DOM's")
  case (dom, children1) of
    (Left e, Left e') -> when (e /= e') (failure "foldElements error differs")
    (Right d, Right k) ->
      when (k /= sum [B.length (elementName c) | c <- children (docRoot d)]) (failure "foldElements differs from the DOM")
    _ -> failure "foldElements and the DOM disagree on acceptance"
  where
    failure msg = assertFailure (label ++ ": " ++ msg)

-- | Run the compact document's accessors that decode deferred text.
forceCompact :: Either XmlError C.Document -> IO ()
forceCompact (Left e) = evaluate (rnf (show e))
forceCompact (Right d) = do
  let r = C.root d
  evaluate (rnf (C.toDocument d))
  evaluate (rnf (C.textContent r))
  evaluate (rnf (map C.text (allNodes r)))

-- | A fold counting the bytes of text and CDATA; the result, forced.
forceSax :: B.ByteString -> IO (Either XmlError Int)
forceSax input = do
  let count c t = c + B.length t
      r = SAX.fold SAX.defaultHandler { SAX.onText = count, SAX.onCData = count } 0 input
  evaluate (rnf (either show show r))
  pure r

-- | Every node of a compact tree.
allNodes :: C.Node -> [C.Node]
allNodes nd = nd : concatMap allNodes (C.children nd)

-- | Lengths to cut a file at: all of them for small files, a spread of them
-- (including both ends) for large ones.
cuts :: Int -> [Int]
cuts n
  | n <= 4096 = [0 .. n]
  | otherwise = [0 .. 256] ++ [n - 256 .. n] ++ [257, 257 + step .. n - 257]
  where step = max 1 (n `div` 512)

-- | A deterministic pseudo-random stream (xorshift).
randoms :: Int -> [Int]
randoms seed = drop 1 (iterate next (seed * 2654435761 + 1))
  where
    next x0 =
      let x1 = x0 `xor` (x0 * 8192)
          x2 = x1 `xor` (x1 `shiftR` 7)
          x3 = x2 `xor` (x2 * 131072)
      in x3 `mod` 2147483647

-- | Copies of the file with a few bytes overwritten, drawn from bytes that
-- matter to XML.
mutations :: Int -> B.ByteString -> [B.ByteString]
mutations seed bs
  | B.null bs = []
  | otherwise = take 8 (go (randoms seed))
  where
    interesting = B.pack (map (fromIntegral . fromEnum) "<>&;#x'\"]/!?-=\r\n \t" ++ [0x00, 0xC3, 0xA9, 0xEF, 0xBF, 0xBE])
    -- each mutation overwrites one byte, and half of them also cut the
    -- input shortly after it
    go (posSeed : byteSeed : cutSeed : rest) =
      let i = posSeed `mod` B.length bs
          w = B.index interesting (byteSeed `mod` B.length interesting)
          cut = if even cutSeed then B.length bs else i + 1 + cutSeed `mod` 16
      in B.take cut (B.take i bs <> B.singleton w <> B.drop (i + 1) bs) : go rest
    go _ = []

fuzzTests :: IO TestTree
fuzzTests = do
  let root = "test/xmlts/xmlconf"
  present <- doesDirectoryExist root
  files <- if present then xmlFiles root else pure []
  pure $ testGroup "guard page"
    [ if null files
        then testCase "cut and mutated W3C files (skipped: run scripts/fetch-xmlts.sh)" (pure ())
        else testCase "reads stay in bounds on cut and mutated W3C files" $
          forM_ (zip [1 ..] files) \(k, f) -> do
            bs <- B.readFile f
            let inputs =
                  [ (f ++ " cut at " ++ show c, B.take c bs) | c <- cuts (B.length bs) ]
                    ++ [ (f ++ " mutation " ++ show j, m) | (j, m) <- zip [1 :: Int ..] (mutations k bs) ]
            withGuard (B.length bs + 32) \g -> mapM_ (uncurry (parseAtGuard g)) inputs
    , testCase "reads stay in bounds on UTF-16 input" $
        withGuard 4096 \g -> mapM_ (\ws -> parseAtGuard g (show ws) (B.pack ws))
            [ -- UTF-16LE cut inside a code unit, and after a lone high surrogate
              [0xFF, 0xFE, 0x3C], [0xFF, 0xFE, 0x3C, 0, 0x00], [0xFF, 0xFE, 0x3C, 0, 0x00, 0xD8]
            , [0xFF, 0xFE, 0x3C, 0, 0x00, 0xD8, 0x00]
              -- UTF-16BE cut inside a low surrogate
            , [0xFE, 0xFF, 0, 0x3C, 0xD8, 0x00, 0xDC]
              -- no BOM, detected from "<?" and cut
            , [0x3C, 0, 0x3F, 0, 0x78], [0, 0x3C, 0, 0x3F, 0xD8] ]
    , testCase "reads stay in bounds on tricky endings" $
        withGuard 4096 \g -> mapM_ (\str -> parseAtGuard g (show str) (B.pack (map (fromIntegral . fromEnum) str)))
          [ "<a>&", "<a>&#", "<a>&#x", "<a>&#x4", "<a>&amp", "<a>x&lt", "<a>\r", "<a>]]", "<a>]"
          , "<a b='&", "<a b='&#", "<a b=\"x\r", "<a></a", "<a></", "<a><!--", "<a><!-", "<a><![CDATA["
          , "<a><?p", "<a><?p ?", "<!DOCTYPE a [<!ENTITY e 'x'>]><a>&e", "<a>\xEF", "<a>\xEF\xBF"
          , "<\xC3", "<a \xE2\x82", "<a>&\xF0\x9F" ]
    ]

xmlFiles :: FilePath -> IO [FilePath]
xmlFiles dir = do
  entries <- map (dir </>) . sort <$> listDirectory dir
  subdirs <- filterM doesDirectoryExist entries
  here <- filterM doesFileExist [ e | e <- entries, ".xml" `isSuffixOf` e ]
  rest <- concat <$> mapM xmlFiles subdirs
  pure (sort here ++ rest)

#endif
