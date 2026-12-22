-- | Saving/loading to files, with serialization and compression.
module Game.LambdaHack.Common.HSFile
  ( encodeEOF, strictDecodeEOF
  , tryCreateDir, doesFileExist, tryWriteFile, readFile, renameFile
#ifdef EXPOSE_INTERNAL
    -- * Internal operations
  , encodeData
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
import           System.Directory
import           System.FilePath
import           System.IO
  ( IOMode (..)
  , hClose
  , hSetEncoding
  , openBinaryFile
  , openFile
  , utf8
  , withBinaryFile
  , withFile
  )

-- | Serialize and save data.
-- Note that LBS.writeFile opens the file in binary mode.
encodeData :: Binary a => FilePath -> a -> IO ()
encodeData path a = do
  let tmpPath = path <.> "tmp"
  Ex.bracketOnError
    (openBinaryFile tmpPath WriteMode)
    (\h -> hClose h >> removeFile tmpPath)
    (\h -> do
       LBS.hPut h . encode $ a
       hClose h
       renameFile tmpPath path
    )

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
-- The content is first written to a temporary file, which is then
-- renamed to the target path, so that a game interrupted mid-write leaves
-- no truncated file behind, which, existing, would never be rewritten.
tryWriteFile :: FilePath -> Text -> IO ()
tryWriteFile path content = do
  fileExists <- doesFileExist path
  unless fileExists $ do
    let tmpPath = path <.> "tmp"
    Ex.handle (\(ex :: Ex.IOException) -> print $ show ex) $
      Ex.bracketOnError
        (openFile tmpPath WriteMode)
        (\h -> hClose h >> removeFile tmpPath)
        (\h -> do
           hSetEncoding h utf8
           T.hPutStr h content
           hClose h
           renameFile tmpPath path
        )

-- | Read a text file in UTF-8, as 'tryWriteFile' writes it, or, where
-- the file is not UTF-8, in the locale encoding, as versions before
-- issue #302's fix wrote it.
readFile :: FilePath -> IO String
readFile path =
  T.unpack <$> Ex.catch (withFile path ReadMode $ \h -> do
                           hSetEncoding h utf8
                           T.hGetContents h)
                        (\(_ :: Ex.IOException) -> T.readFile path)
