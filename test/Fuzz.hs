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
import Data.List (isSuffixOf)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

import Text.XML.Fast
import Text.XML.Fast.Compact qualified as C
import Text.XML.Fast.SAX qualified as SAX

#if defined(mingw32_HOST_OS)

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
  bracket
    (do p <- c_mmap nullPtr size (protRead + protWrite) (mapPrivate + mapAnonymous) (-1) 0
        when (p == nullPtr `plusPtr` (-1)) (fail "mmap failed")
        r <- c_mprotect (p `plusPtr` ((pages - 1) * ps)) (fromIntegral ps) protNone
        when (r /= 0) (fail "mprotect failed")
        pure p)
    (\p -> c_munmap p size)
    (\p -> act (castPtr p `plusPtr` ((pages - 1) * ps)))

-- | Parse the bytes as an input that ends right at the guard page. Everything
-- is forced before the buffer goes away, and nothing that could point into
-- it is returned.
parseAtGuard :: Ptr Word8 -> B.ByteString -> IO ()
parseAtGuard guard bs = do
  let n = B.length bs
      dst = guard `plusPtr` negate n
  BU.unsafeUseAsCString bs \src -> copyBytes dst (castPtr src) n
  input <- BU.unsafePackCStringLen (castPtr dst, n)
  let dom = parse input
      compact = C.parse input
  evaluate (rnf dom)
  _ <- evaluate case compact of
    Left e -> length (show e)
    Right d ->
      let r = C.root d
      in B.length (C.textContent r) + sum (map (B.length . C.text) (allNodes r))
           + either (const 0) (const 1) (fmap (rnf . C.toDocument) compact)
  _ <- evaluate (either (length . show) id (SAX.fold SAX.defaultHandler { SAX.onText = \c t -> c + B.length t } 0 input))
  -- the two DOMs must still agree on what they accept
  case (dom, compact) of
    (Right a, Right b) -> when (C.toDocument b /= a) (assertFailure "compact DOM differs")
    (Left _, Right _) -> assertFailure "compact DOM accepted what the DOM rejected"
    (Right _, Left _) -> assertFailure "compact DOM rejected what the DOM accepted"
    _ -> pure ()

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
  where next x0 = let x1 = x0 `xor` (x0 * 8192); x2 = x1 `xor` (x1 `shiftR` 7); x3 = x2 `xor` (x2 * 131072) in x3 `mod` 2147483647

-- | Copies of the file with a few bytes overwritten, drawn from bytes that
-- matter to XML.
mutations :: Int -> B.ByteString -> [B.ByteString]
mutations seed bs
  | B.null bs = []
  | otherwise = take 8 (go (randoms seed))
  where
    interesting = B.pack (map (fromIntegral . fromEnum) "<>&;#x'\"]/!?-=\r\n \t" ++ [0x00, 0xC3, 0xA9, 0xEF, 0xBF, 0xBE])
    go (a : b : c : rest) =
      let i = a `mod` B.length bs
          w = B.index interesting (b `mod` B.length interesting)
          cut = if even c then B.length bs else i + 1 + c `mod` 16
      in B.take cut (B.take i bs <> B.singleton w <> B.drop (i + 1) bs) : go rest
    go _ = []

fuzzTests :: IO TestTree
fuzzTests = do
  let root = "test/xmlts/xmlconf"
  present <- doesDirectoryExist root
  files <- if present then xmlFiles root else pure []
  pure $ testGroup "guard page"
    [ testCase "reads stay in bounds on cut and mutated W3C files" $
        if null files then pure () else
          forM_ (zip [1 ..] files) \(k, f) -> do
            bs <- B.readFile f
            let inputs = [ B.take c bs | c <- cuts (B.length bs) ] ++ mutations k bs
            withGuard (B.length bs + 32) \g -> mapM_ (parseAtGuard g) inputs
    , testCase "reads stay in bounds on UTF-16 input" $
        withGuard 4096 \g -> mapM_ (parseAtGuard g . B.pack)
            [ [0xFF, 0xFE, 0x3C], [0xFF, 0xFE, 0x3C, 0, 0x00], [0xFF, 0xFE, 0x3C, 0, 0x00, 0xD8]
            , [0xFF, 0xFE, 0x3C, 0, 0x00, 0xD8, 0x00], [0xFE, 0xFF, 0, 0x3C, 0xD8, 0x00, 0xDC]
            , [0x3C, 0, 0x3F, 0, 0x78], [0, 0x3C, 0, 0x3F, 0xD8] ]
    , testCase "reads stay in bounds on tricky endings" $
        withGuard 4096 \g -> mapM_ (parseAtGuard g . B.pack . map (fromIntegral . fromEnum))
          [ "<a>&", "<a>&#", "<a>&#x", "<a>&#x4", "<a>&amp", "<a>x&lt", "<a>\r", "<a>]]", "<a>]"
          , "<a b='&", "<a b='&#", "<a b=\"x\r", "<a></a", "<a></", "<a><!--", "<a><!-", "<a><![CDATA["
          , "<a><?p", "<a><?p ?", "<!DOCTYPE a [<!ENTITY e 'x'>]><a>&e", "<a>\xEF", "<a>\xEF\xBF"
          , "<\xC3", "<a \xE2\x82", "<a>&\xF0\x9F" ]
    ]

xmlFiles :: FilePath -> IO [FilePath]
xmlFiles dir = do
  entries <- map (dir </>) <$> listDirectory dir
  subdirs <- filterM doesDirectoryExist entries
  here <- filterM doesFileExist [ e | e <- entries, ".xml" `isSuffixOf` e ]
  rest <- concat <$> mapM xmlFiles subdirs
  pure (here ++ rest)

#endif
