{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MultiWayIf #-}

{- | Reading a file for the parsers without copying it into memory.

The parsers take the whole document as one strict 'B.ByteString'.
'B.readFile' gets one by copying the file onto the heap, which for a file
of several gigabytes needs as much free memory. 'mapFile' maps the file
into the address space instead: the operating system reads its pages as
the parser reaches them, and can drop them again when memory is short, as
they can be read back from the file. Parse a huge file with the SAX
interface ("Text.XML.Fast.SAX", "Text.XML.Fast.SAX.IO"), which builds no
tree, or with 'Text.XML.Fast.SAX.IO.forEachElement', which builds one
record at a time, so that memory use stays small however large the file.

Two costs remain proportional to the file. The input is checked to be
valid UTF-8 before parsing starts, which reads it once more (fast, but
from disk again if it does not fit in memory). And a document in UTF-16
or ISO-8859-1 is transcoded to UTF-8 in memory: huge files should be UTF-8
or ASCII. The entity expansion limit grows with the size of the input
('Text.XML.Fast.Types.optEntityExpansionRatio'), so a large file may use
entities throughout.

@
countElements :: FilePath -> IO (Either XmlError Int)
countElements path = SAX.fold handler 0 \<$\> mapFile path
  where handler = SAX.defaultHandler { SAX.onStartElement = \\n _ _ -> n + 1 }
@
-}
module Text.XML.Fast.File (
    mapFile,
) where

import Data.ByteString qualified as B

#if defined(mingw32_HOST_OS) || defined(wasm32_HOST_ARCH)
#define READ_FILE
#endif

#if !defined(READ_FILE)
import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.ByteString.Internal qualified as BI
import Foreign.C.Error (throwErrnoPath)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Concurrent qualified as FC
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import System.Posix.Files (fileSize, getFdStatus, isRegularFile)
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (COff (..))
#endif

{- | The contents of a file, mapped into memory rather than read: the
bytes are loaded from the file as they are used. The mapping is removed
once the result (and every slice of it) is garbage.

The file must not change while the result is in use. If it is truncated,
reading the missing part stops the program with a bus error (SIGBUS),
which cannot be caught. If its bytes change, they may no longer be the
valid UTF-8 that the parser checked for and relies on, and reading them
can go past the end of the file's memory.

Something that is not a regular file (a pipe, a terminal) is read into
memory with 'B.readFile', as it cannot be mapped. On Windows and WASI,
every file is read with 'B.readFile'.
-}
mapFile :: FilePath -> IO B.ByteString
#if defined(READ_FILE)
mapFile = B.readFile
#else
mapFile path =
    bracket (openFd path ReadOnly defaultFileFlags) closeFd \fd -> do
        st <- getFdStatus fd
        let size = fromIntegral (fileSize st) :: Int
        if
            | not (isRegularFile st) -> B.readFile path
            | size == 0 -> pure B.empty
            | otherwise -> do
                let len = fromIntegral size :: CSize
                p <- c_mmap nullPtr len protRead mapPrivate (fromIntegral fd) 0
                when (p == mapFailed) (throwErrnoPath "mapFile" path)
                -- a hint only: read ahead, and drop pages once they are behind
                void (c_madvise p len madvSequential)
                fp <- FC.newForeignPtr (castPtr p) (void (c_munmap p len))
                pure (BI.BS fp size)

foreign import capi unsafe "sys/mman.h mmap"
    c_mmap :: Ptr () -> CSize -> CInt -> CInt -> CInt -> COff -> IO (Ptr ())
foreign import capi unsafe "sys/mman.h munmap"
    c_munmap :: Ptr () -> CSize -> IO CInt
foreign import capi unsafe "sys/mman.h madvise"
    c_madvise :: Ptr () -> CSize -> CInt -> IO CInt
foreign import capi "sys/mman.h value PROT_READ" protRead :: CInt
foreign import capi "sys/mman.h value MAP_PRIVATE" mapPrivate :: CInt
foreign import capi "sys/mman.h value MADV_SEQUENTIAL" madvSequential :: CInt
foreign import capi "sys/mman.h value MAP_FAILED" mapFailed :: Ptr ()
#endif
