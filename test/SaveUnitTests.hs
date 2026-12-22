-- | The collector of save cycles and the choice of the save a start restores:
-- each case delivers parts through "Game.LambdaHack.Common.Save" and reads
-- back the files it writes, natively over @HSFile.hs@ in a scratch directory
-- and under wasm over @WasmFile.hs@, against the @localStorage@ stub that
-- @ts-src/run-wasm-test.mjs@ installs, so that @cabal test@ and @make
-- test-wasm@ each check one backend. Natively also which savefiles a game
-- locks.
module SaveUnitTests (saveUnitTests) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import           Control.Concurrent (threadDelay)
import qualified Control.Exception as Ex
import qualified Data.EnumMap.Strict as EM
import           Data.Version (Version, makeVersion)
import           System.Timeout (timeout)
import           Test.Tasty
import           Test.Tasty.HUnit

import qualified Game.LambdaHack.Common.File as File
import qualified Game.LambdaHack.Common.Save as Save
import           Game.LambdaHack.Common.Types (FactionId)

#ifndef USE_WASMFILE
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)

import Game.LambdaHack.Common.ClientOptions
import Game.LambdaHack.Content.RuleKind (emptyRuleContent)
#endif

saveUnitTests :: TestTree
saveUnitTests = testGroup "saveUnitTests" $
  [ testCase "a complete cycle writes one file, and its parts restore" $
      withScratch "complete" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        saveCycle collector file "1"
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
        saveCycle collector file "1"
        gen2 <- Save.startSaveCycle collector file version factions
        mapM_ (deliver collector gen2 "2") $ init parties
        readParts file >>= (@?= expected "1")
  , testCase "a cycle keeps the save it replaces as the previous one" $
      withScratch "previous" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        forM_ ["1", "2", "3"] $ saveCycle collector file
        readParts file >>= (@?= expected "3")
        readParts (Save.previousPath file) >>= (@?= expected "2")
  , testCase "the newest save is restored where both can be" $
      withScratch "newest" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        readNewest file >>= (@?= (False, Nothing))
        forM_ ["1", "2"] $ saveCycle collector file
        readNewest file >>= (@?= (False, Just $ expected "2"))
  , testCase "a save whose write was interrupted leaves the previous one" $
      withScratch "missing" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        -- As left between the renaming of the old file and the writing
        -- of the new one.
        File.renameFile file $ path "unwritten"
        readNewest file >>= (@?= (False, Just $ expected "1"))
        saveCycle collector file "3"
        readParts (Save.previousPath file) >>= (@?= expected "1")
  , testCase "a write that is refused fails as a save not written" $
      withScratch "refused" $ \path -> do
        collector <- Save.newSaveCollector
        r <- Ex.try $ saveCycle collector (refused path) "1"
        case r of
          Left Save.SaveNotWritten{} -> return ()
          Right () -> assertFailure "the save was written"
  , testCase "a write that is refused is reported with another save waiting" $
      withScratch "waiting" $ \path -> do
        collector <- Save.newSaveCollector
        gen <- Save.startSaveCycle collector (refused path) version []
        r <- Ex.try $ timeout 10000000
                    $ Save.wrapInSaves collector (const Save.SaveServer)
                    $ \toSave -> Ex.uninterruptibleMask_ $ do
          Save.saveToChan toSave gen ("1" :: String)
          threadDelay 100000  -- lets the save thread fail
          Save.saveToChan toSave gen "2"
        case r of
          Left (e :: Ex.SomeException) ->
            assertBool ("the error names the file: " ++ show e) $
              "Game.sav" `isInfixOf` show e
          Right Nothing -> assertFailure "the end waits for ever"
          Right (Just ()) -> assertFailure "the save was written"
  , testCase ("a damaged save is moved aside and the previous one restored"
              ++ " and kept") $
      withScratch "damaged" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        damage file
        readNewest file >>= (@?= (True, Just $ expected "1"))
        File.doesFileExist file >>= (@?= False)
        File.doesFileExist (path "unreadable.Game.sav") >>= (@?= True)
        saveCycle collector file "3"
        readParts file >>= (@?= expected "3")
        readParts (Save.previousPath file) >>= (@?= expected "1")
  , testCase "a damaged save moved aside outlasts a crash" $
      withScratch "damagedCrash" $ \path -> do
        let file = path "Game.sav"
            aside = path "bkp.Game.sav"
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        Save.bkpSave file
        -- Another game, whose newest save is damaged.
        forM_ ["3", "4"] $ saveCycle collector file
        damage file
        readNewest file >>= (@?= (True, Just $ expected "3"))
        readParts aside >>= (@?= expected "2")
        -- It crashes before its next save.
        Save.bkpSave file
        readParts aside >>= (@?= expected "2")
        readParts (Save.previousPath aside) >>= (@?= expected "3")
        File.doesFileExist (path "unreadable.Game.sav") >>= (@?= True)
  , testCase "with both saves damaged the restore fails, moving neither" $
      withScratch "bothDamaged" $ \path -> do
        let file = path "Game.sav"
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        damage file
        damage $ Save.previousPath file
        r <- Ex.try $ readNewest file
        case r of
          Left (_ :: Ex.SomeException) -> return ()
          Right res -> assertFailure $ "restored: " ++ show res
        File.doesFileExist file >>= (@?= True)
        File.doesFileExist (Save.previousPath file) >>= (@?= True)
  , testCase ("saves moved aside are restored by dropping the prefix"
              ++ " from their names") $
      withScratch "bkp" $ \path -> do
        let file = path "Game.sav"
            previous = Save.previousPath file
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        Save.bkpSave file
        readNewest file >>= (@?= (False, Nothing))
        File.renameFile (path "bkp.Game.sav") file
        File.renameFile (path "bkp.Game.sav.old") previous
        readParts file >>= (@?= expected "2")
        readParts previous >>= (@?= expected "1")
  , testCase "a crash deletes no save that an earlier one moved aside" $
      withScratch "bkpTwice" $ \path -> do
        let file = path "Game.sav"
            previous = Save.previousPath file
            aside = path "bkp.Game.sav"
            previousAside = path "bkp.Game.sav.old"
            bothAside = do
              readParts aside >>= (@?= expected "2")
              readParts previousAside >>= (@?= expected "1")
        collector <- Save.newSaveCollector
        forM_ ["1", "2"] $ saveCycle collector file
        Save.bkpSave file
        bothAside
        -- Only one of the two is put back before the next crash.
        File.renameFile aside file
        Save.bkpSave file
        bothAside
        File.renameFile previousAside previous
        Save.bkpSave file
        bothAside
        -- And none.
        Save.bkpSave file
        bothAside
  , testCase "a save from another version is refused by its version" $
      withScratch "version" $ \path -> do
        let file = path "Game.sav"
        -- Laid out differently, too, so that its decoding would fail.
        File.encodeEOF file (makeVersion [1, 3, 0]) True
        r <- Ex.try $ readParts file
        case r of
          Left (e :: Ex.SomeException) ->
            assertBool ("the error names the versions: " ++ show e) $
              "from an incompatible version 1.3.0" `isInfixOf` show e
          Right res -> assertFailure $ "restored: " ++ show res
  ]
  ++ lockTests

-- | The locks on the savefiles, and none under wasm, where the page takes the
-- lock.
lockTests :: [TestTree]
#ifdef USE_WASMFILE
lockTests = []
#else
lockTests =
  [ testCase "the savefile in use is locked, whatever the command line named" $
      withScratch "locked" $ \path -> withHome (path "") $ do
        let plain = defClientOptions
            other = defClientOptions {ssavePrefix = "other"}
            benchmark = defClientOptions {sbenchmark = True}
            -- Whether a second game is refused the savefile of the options in
            -- use, those of the command line being given first.
            locked cmdline inUse =
              Save.withSavesLocked emptyRuleContent cmdline
              $ Save.withOverrideLocked emptyRuleContent cmdline inUse $ do
                r <- Ex.try $ Save.withSavesLocked emptyRuleContent inUse
                            $ return ()
                case r of
                  Left Save.SavesInUse{} -> return True
                  Right () -> return False
        locked plain plain >>= (@?= True)
        locked other plain >>= (@?= True)
        locked benchmark plain >>= (@?= True)
        locked plain benchmark >>= (@?= False)
  ]

-- | Run an action with the directory given as the home directory.
withHome :: FilePath -> IO a -> IO a
withHome dir act =
  Ex.bracket (lookupEnv "HOME" <* setEnv "HOME" dir)
             (maybe (unsetEnv "HOME") (setEnv "HOME")) (const act)
#endif

version :: Version
version = makeVersion [1, 2, 3]

factions :: [FactionId]
factions = [toEnum 1, toEnum 2]

-- | The server and the clients of 'factions'.
parties :: [Save.SaveParty]
parties = Save.SaveServer : map Save.SaveClient factions

-- | Start a cycle of the mark given and deliver its every part.
saveCycle :: Save.SaveCollector -> FilePath -> String -> IO ()
saveCycle collector file mark = do
  gen <- Save.startSaveCycle collector file version factions
  mapM_ (deliver collector gen mark) parties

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
  Just save <- Save.readSave version file
  decodeParts save

-- | The same parts of the save that a start restores, if any, and whether
-- the newest save failed to load.
readNewest :: FilePath -> IO (Bool, Maybe (String, [(FactionId, String)]))
readNewest file = do
  (merr, msave) <- Save.readNewestSave version file
  parts <- mapM decodeParts msave
  return (isJust merr, parts)

decodeParts :: (String, EM.EnumMap FactionId Save.SavePart)
            -> IO (String, [(FactionId, String)])
decodeParts (ser, cliParts) = do
  clis <- mapM Save.decodePart cliParts
  return (ser, EM.assocs clis)

-- | A savefile the backend refuses to write: natively one in a directory that
-- neither exists nor can be created, for want of the one above it; under wasm
-- a key under the prefix the driver's @localStorage@ refuses with the error a
-- full browser storage throws.
refused :: (String -> FilePath) -> FilePath
#ifdef USE_WASMFILE
refused path = "quotaExceeded/" ++ path "Game.sav"
#else
refused path = path "absent" </> "absent" </> "Game.sav"
#endif

-- | Replace a save with a file that is none. Under wasm lz-string
-- decompresses this item to null.
damage :: FilePath -> IO ()
damage file = do
  File.renameFile file $ file ++ ".undamaged"
  File.tryWriteFile file "damaged"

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
