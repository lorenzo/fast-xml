{-# LANGUAGE CPP #-}

{- | Turning UTF-8 'B.ByteString's that are already known to be valid into
'T.Text', without validating them and, when possible, without copying.
-}
module Text.XML.Fast.Internal.Text (
    utf8Text,
) where

import Control.Monad.ST (stToIO)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import GHC.Exts (Int (I#), byteArrayContents#, minusAddr#, runRW#, unsafeFreezeByteArray#)
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents (..), unsafeWithForeignPtr)
import System.IO.Unsafe (unsafeDupablePerformIO)
#if MIN_VERSION_text(2,1,0)
import Data.Array.Byte (ByteArray (..))
#else
import Data.Text.Array (Array (ByteArray))
#endif

{- | View bytes as 'T.Text'. The caller guarantees they are valid UTF-8.

A 'B.ByteString' allocated by GHC (as by 'BI.create', 'BI.unsafeCreateUptoN'
or @Data.ByteString.readFile@) sits in a heap byte array, and the 'T.Text'
shares it, so this is O(1). Other buffers (memory-mapped, foreign or
literal) are copied.
-}
utf8Text :: B.ByteString -> T.Text
utf8Text (BI.BS fp@(ForeignPtr addr contents) len)
    | len == 0 = T.empty
    | otherwise = case contents of
        PlainPtr mba -> share mba
        MallocPtr mba _ -> share mba
        _ -> copy
  where
    share mba = case runRW# (\s -> unsafeFreezeByteArray# mba s) of
        (# _, ba #) -> Text (ByteArray ba) (I# (minusAddr# addr (byteArrayContents# ba))) len
    copy = unsafeDupablePerformIO $ unsafeWithForeignPtr fp \p -> stToIO do
        marr <- A.new len
        A.copyFromPointer marr 0 p len
        arr <- A.unsafeFreeze marr
        pure (Text arr 0 len)
{-# INLINE utf8Text #-}
