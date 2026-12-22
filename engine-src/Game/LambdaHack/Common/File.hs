-- | Saving/loading to files, with serialization and compression.
module Game.LambdaHack.Common.File
  ( encodeEOF, strictDecodeEOF
  , tryCreateDir, doesFileExist, tryWriteFile, readFile, renameFile, removeFile
  , withLockFile
#ifdef USE_WASMFILE
    -- * Operations both internal and used in unit tests
  , compressToUTF16, decompressFromUTF16
#endif
  ) where

import Prelude ()

#ifdef USE_WASMFILE
import Game.LambdaHack.Common.WasmFile
#else
import Game.LambdaHack.Common.HSFile
#endif
