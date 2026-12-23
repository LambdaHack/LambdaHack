-- | A place for the files of the cases that write some, over whichever backend
-- "Game.LambdaHack.Common.File" is built with.
module ScratchSpace
  ( withScratch, refused
  ) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

#ifndef USE_WASMFILE
import qualified Control.Exception as Ex
import           System.Directory
  (createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import           System.FilePath ((</>))
import           System.IO.Error (isAlreadyExistsError)
#endif

-- | Run a case's file operations in a scratch space of the name given, naming
-- each file through the function given: natively a fresh temporary directory,
-- removed afterwards; under wasm a key prefix, the backend there being the
-- driver's in-memory @localStorage@, so that cases sharing a name have to name
-- their files apart.
withScratch :: String -> ((String -> FilePath) -> IO a) -> IO a
#ifdef USE_WASMFILE
withScratch name k = k ((name ++ "/") ++)
#else
withScratch name k = do
  tmp <- getTemporaryDirectory
  Ex.bracket (fresh tmp (0 :: Int)) removeDirectoryRecursive (k . (</>))
 where
  fresh tmp n = do
    let dir = tmp </> ("LambdaHack-" ++ name ++ "-" ++ show n)
    r <- Ex.try (createDirectory dir) :: IO (Either Ex.IOException ())
    case r of
      Right () -> return dir
      Left e | isAlreadyExistsError e -> fresh tmp (n + 1)
             | otherwise -> Ex.throwIO e
#endif

-- | A file name the backend refuses to write: natively one in a directory that
-- neither exists nor can be created, for want of the one above it; under wasm
-- a key under the prefix the driver's @localStorage@ refuses with the error a
-- full browser storage throws.
refused :: (String -> FilePath) -> FilePath
#ifdef USE_WASMFILE
refused path = "quotaExceeded/" ++ path "refused"
#else
refused path = path "absent" </> "absent" </> "refused"
#endif
