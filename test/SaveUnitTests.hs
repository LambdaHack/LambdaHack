-- | The save cycles' collector: each case delivers parts through
-- "Game.LambdaHack.Common.Save" and reads the file it writes back,
-- natively over @HSFile.hs@ in a scratch directory and under wasm over
-- @WasmFile.hs@, against the @localStorage@ stub that
-- @ts-src/run-wasm-test.mjs@ installs, so that @cabal test@
-- and @make test-wasm@ each check one backend.
module SaveUnitTests (saveUnitTests) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import qualified Data.EnumMap.Strict as EM
import           Data.Version (Version, makeVersion)
import           Test.Tasty
import           Test.Tasty.HUnit

import qualified Game.LambdaHack.Common.File as File
import qualified Game.LambdaHack.Common.Save as Save
import           Game.LambdaHack.Common.Types (FactionId)

#ifndef USE_WASMFILE
import qualified Control.Exception as Ex
import           System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import           System.FilePath (takeDirectory, takeFileName, (</>))
import           System.IO.Error (isAlreadyExistsError)
#endif

saveUnitTests :: TestTree
saveUnitTests = testGroup "saveUnitTests"
  [ testCase "a complete cycle writes one file, and its parts restore" $
      withScratch "complete" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        gen <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen "1") parties
        onlyFile file
        readParts file >>= (@?= expected "1")
  , testCase ("the parts may arrive in any order, and no file appears"
              ++ " until the last") $
      forM_ (zip [0 :: Int ..] $ permutations parties) $ \(n, order) ->
        withScratch ("order" ++ show n) $ \path -> do
          let file = path "Game.sav"
          collector <- Save.newSaveCollector
          gen <- Save.startSaveCycle collector file version factions
          forM_ (init order) $ \party -> do
            deliver collector gen "1" party
            File.doesFileExist file >>= (@?= False)
          deliver collector gen "1" $ last order
          readParts file >>= (@?= expected "1")
  , testCase "a part of a superseded cycle is ignored" $
      withScratch "superseded" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        gen1 <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen1 "1") $ init parties
        gen2 <- Save.startSaveCycle collector file version factions
        -- The part completing the first cycle, delivered late.
        deliver collector gen1 "1" $ last parties
        File.doesFileExist file >>= (@?= False)
        forM_ (init parties) $ \party -> do
          deliver collector gen2 "2" party
          File.doesFileExist file >>= (@?= False)
        deliver collector gen2 "2" $ last parties
        readParts file >>= (@?= expected "2")
  , testCase "an interrupted cycle leaves the previous file intact" $
      withScratch "interrupted" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        gen1 <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen1 "1") parties
        gen2 <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen2 "2") $ init parties
        readParts file >>= (@?= expected "1")
  , testCase ("a save moved aside is restored by dropping the prefix"
              ++ " from its name") $
      withScratch "bkp" $ \path -> do
        let file = path "Game.sav"
            bkp = path "bkp.Game.sav"
        collector <- Save.newSaveCollector
        gen <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen "1") parties
        Save.bkpSave file
        File.doesFileExist file >>= (@?= False)
        File.renameFile bkp file
        readParts file >>= (@?= expected "1")
  ]

version :: Version
version = makeVersion [1, 2, 3]

factions :: [FactionId]
factions = [toEnum 1, toEnum 2]

-- | The server and the clients of 'factions'.
parties :: [Save.SaveParty]
parties = Save.SaveServer : map Save.SaveClient factions

-- | Deliver a party's part of a cycle: its name with the cycle's mark.
deliver :: Save.SaveCollector -> Int -> String -> Save.SaveParty -> IO ()
deliver collector gen mark party =
  Save.deliverPart collector gen party $ Save.encodePart $ content mark party

content :: String -> Save.SaveParty -> String
content mark party = show party ++ "/" ++ mark

-- | The parts of the cycle of the mark given, as 'readParts' returns them.
expected :: String -> (String, [(FactionId, String)])
expected mark =
  ( content mark Save.SaveServer
  , map (\fid -> (fid, content mark $ Save.SaveClient fid)) factions )

-- | The server's part and the clients' parts of a save, decoded.
readParts :: FilePath -> IO (String, [(FactionId, String)])
readParts file = do
  Just (ser, cliParts) <- Save.readSave version file
  clis <- mapM Save.decodePart cliParts
  return (ser, EM.assocs clis)

-- | Check that a save file exists and, natively, that it is the only file
-- of its directory.
onlyFile :: FilePath -> IO ()
#ifdef USE_WASMFILE
onlyFile file = File.doesFileExist file >>= (@?= True)
#else
onlyFile file = listDirectory (takeDirectory file) >>= (@?= [takeFileName file])
#endif

-- | Run a case's saves in a fresh scratch space of its own, naming each
-- file through the function given: natively a temporary directory,
-- removed afterwards; under wasm a key prefix, the backend there being
-- the driver's in-memory @localStorage@.
withScratch :: String -> ((String -> FilePath) -> IO a) -> IO a
#ifdef USE_WASMFILE
withScratch name k = k (("saveUnit/" ++ name ++ "/") ++)
#else
withScratch name k = do
  tmp <- getTemporaryDirectory
  Ex.bracket (fresh tmp (0 :: Int)) removeDirectoryRecursive (k . (</>))
 where
  fresh tmp n = do
    let dir = tmp </> ("LambdaHack-saveUnit-" ++ name ++ "-" ++ show n)
    r <- Ex.try (createDirectory dir) :: IO (Either Ex.IOException ())
    case r of
      Right () -> return dir
      Left e | isAlreadyExistsError e -> fresh tmp (n + 1)
             | otherwise -> Ex.throwIO e
#endif
