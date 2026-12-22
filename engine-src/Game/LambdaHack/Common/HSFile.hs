-- | Saving/loading to files, with serialization and compression.
module Game.LambdaHack.Common.HSFile
  ( encodeEOF, strictDecodeEOF
  , tryCreateDir, doesFileExist, tryWriteFile, readFile, renameFile, removeFile
  , withLockFile
#ifdef EXPOSE_INTERNAL
    -- * Internal operations
  , encodeData, replaceFile, syncToDisk
#endif
  ) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import qualified Codec.Compression.Zlib as Z
import qualified Control.Exception as Ex
import           Data.Binary
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import qualified Data.Text.IO as T
import           Data.Version
import           Foreign.C.Error (throwErrnoIfMinus1Retry_)
import           Foreign.C.Types (CInt (..))
import           GHC.IO.FD (FD (..))
import           GHC.IO.Handle.FD (handleToFd)
import           GHC.IO.Handle.Lock
  (FileLockingNotSupported (..), LockMode (..), hTryLock)
import           GHC.IO.SubSystem (isWindowsNativeIO)
import           System.Directory
import           System.FilePath
import           System.IO
  ( Handle
  , IOMode (..)
  , hClose
  , hFlush
  , hSetEncoding
  , openBinaryFile
  , openFile
  , utf8
  , withBinaryFile
  , withFile
  )
import           System.IO.Error (isAlreadyInUseError)

#ifndef mingw32_HOST_OS
import System.Posix.Internals (setCloseOnExec)
#endif

-- | Serialize and save data.
-- Note that LBS.writeFile opens the file in binary mode.
encodeData :: Binary a => FilePath -> a -> IO ()
encodeData path a =
  replaceFile openBinaryFile path $ \h -> LBS.hPut h $ encode a

-- | Write a file under a temporary name, hand it to the disk by 'syncToDisk'
-- and rename it, so that a write that fails or is interrupted leaves
-- no truncated file under the path given. The function that opens the file
-- is a parameter, since on Windows it decides whether newlines are translated.
replaceFile :: (FilePath -> IOMode -> IO Handle) -> FilePath
            -> (Handle -> IO ())
            -> IO ()
replaceFile open path write = do
  let tmpPath = path <.> "tmp"
  Ex.bracketOnError
    (open tmpPath WriteMode)
    -- On a full disk closing the file fails, too, writing out its buffer.
    (\h -> hClose h `Ex.finally` removeFile tmpPath)
    (\h -> do
       write h
       syncToDisk h
       hClose h
       renameFile tmpPath path
    )

-- | Wait until the system has handed to the disk what was written to a file,
-- which on OS X may then still be in the drive's cache. Without that, a file
-- system is free to record a later renaming of the file first, so that a power
-- outage soon after may leave an empty file under the new name. A handle of
-- the Windows native I/O manager, which is not the default one, has no file
-- descriptor, so there the wait is skipped.
syncToDisk :: Handle -> IO ()
syncToDisk h = unless isWindowsNativeIO $ do
  hFlush h
  fd <- handleToFd h
  throwErrnoIfMinus1Retry_ "syncToDisk" $ c_fsync $ fdFD fd

#ifdef mingw32_HOST_OS
foreign import ccall safe "_commit" c_fsync :: CInt -> IO CInt
#else
foreign import ccall safe "fsync" c_fsync :: CInt -> IO CInt
#endif

-- | Serialize, compress and save data with an EOF marker.
-- The @OK@ is used as an EOF marker to ensure any apparent problems with
-- corrupted files are reported to the user ASAP.
encodeEOF :: Binary b => FilePath -> Version -> b -> IO ()
encodeEOF path v b =
  encodeData path (v, (Z.compress $ encode b, "OK" :: String))

-- | Read, decompress and deserialize data with an EOF marker.
-- The @OK@ EOF marker ensures any easily detectable file corruption
-- is discovered and reported before any value is decoded from
-- the second component and before the file handle is closed.
-- OTOH, binary encoding corruption is not discovered until a version
-- check elswere ensures that binary formats are compatible.
strictDecodeEOF :: Binary b => FilePath -> IO (Version, b)
strictDecodeEOF path =
  withBinaryFile path ReadMode $ \h -> do
    c1 <- LBS.hGetContents h
    let (v1, (c2, s)) = decode c1
        -- Forced to its end, where zlib compares the checksum, since decoding
        -- stops at the end of the value, short of that.
        decompressed = let c = Z.decompress c2 in LBS.length c `seq` c
    return $! if s == ("OK" :: String)
              then (v1, decode decompressed)
              else error $ "Fatal error: corrupted file " ++ path

-- | Try to create a directory, if it doesn't exist. We catch exceptions
-- in case many clients try to do the same thing at the same time.
tryCreateDir :: FilePath -> IO ()
tryCreateDir dir = do
  dirExists <- doesDirectoryExist dir
  unless dirExists $
    Ex.handle (\(_ :: Ex.IOException) -> return ())
              (createDirectory dir)

-- | Try to write a file, given content, if the file not already there.
-- We catch exceptions in case many clients and/or the server try to do
-- the same thing at the same time. The text is written in UTF-8, whatever
-- the locale encoding, which on Windows is a code page, the console's
-- or the ANSI one, unable to encode most characters (issue #302).
--
-- It is written by 'replaceFile', since a truncated file, existing,
-- would never be rewritten.
tryWriteFile :: FilePath -> Text -> IO ()
tryWriteFile path content = do
  fileExists <- doesFileExist path
  unless fileExists $
    Ex.handle (\(ex :: Ex.IOException) -> print $ show ex) $
      replaceFile openFile path $ \h -> do
        hSetEncoding h utf8
        T.hPutStr h content

-- | Read a text file in UTF-8, as 'tryWriteFile' writes it, or, where
-- the file is not UTF-8, in the locale encoding, as versions before
-- issue #302's fix wrote it.
readFile :: FilePath -> IO String
readFile path =
  T.unpack <$> Ex.catch (withFile path ReadMode $ \h -> do
                           hSetEncoding h utf8
                           T.hGetContents h)
                        (\(_ :: Ex.IOException) -> T.readFile path)

-- | Run an action while holding a lock on the file of the path given, creating
-- the file if needed, or, if the lock is already held, by another process
-- or by this one, return @Nothing@ without running the action. The operating
-- system releases the lock when the process ends, however it ends,
-- so the file left behind locks nothing. Where files can't be locked,
-- as on some network drives, the action is run without a lock.
withLockFile :: FilePath -> IO a -> IO (Maybe a)
withLockFile path action =
  Ex.bracket lock (mapM_ hClose) $ \case
    Nothing -> return Nothing
    Just _ -> Just <$> action
 where
  lock = do
    opened <- Ex.try $ openBinaryFile path ReadWriteMode
    case opened of
      -- The runtime refuses to open twice a file this process writes to.
      Left e | isAlreadyInUseError e -> return Nothing
             | otherwise -> Ex.throwIO e
      Right h -> do
#ifndef mingw32_HOST_OS
        -- Otherwise a program the game starts, such as a browser opened
        -- for a link, inherits the file and holds the lock for as long
        -- as it runs, even once the game has ended.
        setCloseOnExec . fdFD =<< handleToFd h
#endif
        locked <- hTryLock h ExclusiveLock
                  `Ex.catches` [ Ex.Handler $ \FileLockingNotSupported ->
                                   return True
                               , Ex.Handler $ \(_ :: Ex.IOException) ->
                                   return True ]
        if locked then return $ Just h else do
          hClose h
          return Nothing
