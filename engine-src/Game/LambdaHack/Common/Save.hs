-- | Saving and restoring game state, used by both server and clients.
--
-- A save cycle saves the state of the server and of the client of every
-- faction. Each party serializes its state in its own save thread and
-- delivers it, as its part of the cycle, to the server's collector, and
-- the party whose part completes the cycle writes all the parts into
-- the save prefix's one file, which the file backend writes atomically.
-- A cycle replaced by a newer one, or interrupted by a crash or a killed
-- process, before all its parts arrive writes nothing, so the file holds
-- the parts of one cycle, the newest completed. On restore, the server reads
-- the file and hands each client its part when it spawns the client.
--
-- The file a cycle replaces is kept beside the new one, as the previous save,
-- and is restored where the newest is missing, as when the process
-- was killed while writing it, or can't be read.
--
-- The server holds the clients' parts, so that a client on another computer
-- needs only a message carrying its part, where a client now calls
-- the collector, and the same player may join from different machines
-- without carrying a save file along.
module Game.LambdaHack.Common.Save
  ( ChanSave, chanCollector, saveToChan, wrapInSaves
  , SaveCollector, SaveParty(..), SavePart, newSaveCollector, startSaveCycle
  , restoreGame, restorePart, compatibleVersion, delayPrint
  , SaveNotWritten(..), asNotWritten, savePath, SavesInUse(..)
  , withSavesLocked, withOverrideLocked, bkpAllSaves
    -- * Operations both internal and used in unit tests
  , deliverPart, encodePart, decodePart, readSave, readNewestSave
  , previousPath, bkpSave
#ifdef EXPOSE_INTERNAL
    -- * Internal operations
  , loopSave, SaveCycle(..), tellRestoreFailed, saveName, gameShortName
  , lockSaves
  , bkpPath, unreadablePath
#endif
  ) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import           Control.Concurrent
import           Control.Concurrent.Async
import qualified Control.Exception as Ex
import           Data.Binary
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.EnumMap.Strict as EM
import qualified Data.Text as T
import qualified Data.Text.IO as T
import           Data.Version
import           System.FilePath
import           System.IO (hFlush, stdout)
import qualified System.Random.SplitMix32 as SM

import Game.LambdaHack.Common.ClientOptions
import Game.LambdaHack.Common.File
import Game.LambdaHack.Common.Misc
import Game.LambdaHack.Common.Types
import Game.LambdaHack.Content.RuleKind
import Game.LambdaHack.Core.Random

-- | The channel to a save thread: the state it is to save, with
-- the generation of its save cycle, and the collector the thread delivers
-- its part to. The server reaches its collector through its channel,
-- so that the server monad's state record, which each update of that state
-- copies, needs no field for it.
data ChanSave a = ChanSave
  { chanToSave    :: MVar (Maybe (Int, a))
  , chanCollector :: SaveCollector
  }

saveToChan :: ChanSave a -> Int -> a -> IO ()
saveToChan ChanSave{chanToSave} gen s = do
  -- Wipe out previous candidates for saving.
  void $ tryTakeMVar chanToSave
  putMVar chanToSave $ Just (gen, s)

-- | Repeatedly serialize snapshots of current state and deliver them
-- to the collector.
--
-- Running with @-N2@ ca reduce @Max pause@ from 0.2s to 0.01s
-- and @bytes copied during GC@ 10-fold, but framerate nor the frequency
-- of not making a backup save are unaffected (at standard backup settings),
-- even with null frontend, because saving takes so few resources.
-- So, generally, backup save settings are relevant only due to latency
-- impact on very slow computers or in JS.
loopSave :: Binary a => (a -> SaveParty) -> ChanSave a -> IO ()
loopSave stateToParty ChanSave{..} =
  loop
 where
  loop = do
    -- Wait until anyting to save.
    ms <- takeMVar chanToSave
    case ms of
      Just (gen, s) -> do
        yield  -- minimize UI lag due to saving
        let !party = stateToParty s
        -- Forced here, so that neither the encoding nor the retention
        -- of the state moves to the thread that writes the file.
        part <- Ex.evaluate $ encodePart s
        deliverPart chanCollector gen party part
        -- Wait until the part is delivered. During that time, the mvar
        -- is continually updated to newest state values.
        loop
      Nothing -> return ()  -- exit

wrapInSaves :: Binary a
            => SaveCollector -> (a -> SaveParty) -> (ChanSave a -> IO b)
            -> IO b
{-# INLINE wrapInSaves #-}
wrapInSaves collector stateToParty exe = do
  -- We don't merge this with the other calls to waitForChildren,
  -- because, e.g., for server, we don't want to wait for clients to exit,
  -- if the server crashes (but we wait for the save to finish).
  chanToSave <- newEmptyMVar
  let toSave = ChanSave {chanToSave, chanCollector = collector}
  a <- async $ loopSave stateToParty toSave
  link a
  let fin = do
        -- Wait until the last save (if any) starts
        -- and tell the save thread to end, unless it has failed,
        -- leaving a later save waiting for ever.
        void $ race (putMVar chanToSave Nothing) (waitCatch a)
        -- Wait 0.5s to flush debug and then until the save thread ends.
        threadDelay 500000
        wait a
  exe toSave `Ex.finally` fin
  -- The creation of, e.g., the initial client state, is outside the 'finally'
  -- clause, but this is OK, since no saves are ordered until 'runActionCli'.
  -- We save often, not only in the 'finally' section, in case of
  -- power outages, kill -9, GHC runtime crashes, etc. For internal game
  -- crashes, C-c, etc., the finalizer would be enough.
  -- If we implement incremental saves, saving often will help
  -- to spread the cost, to avoid a long pause at game exit.

-- | The party whose state a part of a save cycle is: the server,
-- or the client of a faction.
data SaveParty = SaveServer | SaveClient FactionId
  deriving (Show, Eq)

-- | A party's state, serialized.
type SavePart = BS.ByteString

-- | The server's collector of the parts of save cycles: the generation
-- of the newest cycle started, and that cycle, while its file
-- is not written.
newtype SaveCollector = SaveCollector (MVar (Int, Maybe SaveCycle))

-- | A save cycle started and not yet written.
data SaveCycle = SaveCycle
  { cyclePath     :: FilePath
  , cycleVersion  :: Version
  , cycleFactions :: [FactionId]  -- ^ the factions whose parts it expects
  , cycleServer   :: Maybe SavePart
  , cycleClients  :: EM.EnumMap FactionId SavePart
  }

newSaveCollector :: IO SaveCollector
newSaveCollector = SaveCollector <$> newMVar (0, Nothing)

-- | A failure to write a save or the high scores, as on a full disk: an I/O
-- error, and neither one in what is written, which may be computed only then,
-- nor a crash of another thread meanwhile. It ends the game, but casts no doubt
-- on the saves written earlier, so that they are not moved aside then.
newtype SaveNotWritten = SaveNotWritten Ex.IOException

instance Show SaveNotWritten where
  show (SaveNotWritten e) = show e

instance Ex.Exception SaveNotWritten

-- | Run an action that writes a file, failing with 'SaveNotWritten' where
-- the action fails with an I/O error.
asNotWritten :: IO a -> IO a
asNotWritten = Ex.handle (Ex.throwIO . SaveNotWritten)

-- | Start a save cycle of the file, the version and the factions given,
-- replacing the cycle pending, if any, and return its generation.
startSaveCycle :: SaveCollector -> FilePath -> Version -> [FactionId]
               -> IO Int
startSaveCycle (SaveCollector mv) path v fids = modifyMVar mv $ \(newest, _) ->
  let !gen = newest + 1
      cyc = SaveCycle { cyclePath = path
                      , cycleVersion = v
                      , cycleFactions = fids
                      , cycleServer = Nothing
                      , cycleClients = EM.empty }
  in return ((gen, Just cyc), gen)

-- | Store a part of the pending save cycle, ignoring a part of any other,
-- and once the server's part and every expected faction's part are in,
-- write them all into the cycle's file, keeping the file it replaces
-- as the previous save, and clear the cycle. The write is made under
-- the collector's lock, so that no cycle's file can overwrite a newer one's,
-- and fails with 'SaveNotWritten'.
deliverPart :: SaveCollector -> Int -> SaveParty -> SavePart -> IO ()
deliverPart (SaveCollector mv) gen party part =
  modifyMVar_ mv $ \(newest, mcyc) -> case mcyc of
    Just cyc | newest == gen -> do
      let !cyc2 = case party of
            SaveServer -> cyc {cycleServer = Just part}
            SaveClient fid ->
              assert (fid `elem` cycleFactions cyc
                      `blame` (gen, fid, cycleFactions cyc))
                cyc {cycleClients = EM.insert fid part $ cycleClients cyc}
          complete = all (`EM.member` cycleClients cyc2) (cycleFactions cyc2)
      case cycleServer cyc2 of
        Just ser | complete -> do
          let path = cyclePath cyc2
          asNotWritten $ do
            tryCreateDir $ takeDirectory path
            -- Until the write below ends, the file renamed here is the only
            -- save, and it stays the previous one if the write fails, since the
            -- next cycle then finds no file to rename. Natively a copy would
            -- write the old data again, so that a power outage could damage
            -- both files; in the browser renaming is such a copy.
            exists <- doesFileExist path
            when exists $ renameFile path $ previousPath path
            encodeEOF path (cycleVersion cyc2) (ser, cycleClients cyc2)
          return (newest, Nothing)
        _ -> return (newest, Just cyc2)
    _ -> return (newest, mcyc)

-- | Serialize a party's state.
encodePart :: Binary a => a -> SavePart
encodePart = LBS.toStrict . encode

-- | Deserialize a party's state, failing where it does not decode.
decodePart :: Binary a => SavePart -> IO a
decodePart part = case decodeOrFail $ LBS.fromStrict part of
  Left (_, _, err) -> fail $ "Fatal error: corrupted save part: " ++ err
  Right (_, _, a) -> return $! a

-- | Restore a saved game, if it exists, from the file of the prefix given
-- or from the previous one: the server's part, decoded, and the clients'
-- parts. Initialize directory structure and copy over data files, if needed.
restoreGame :: Binary a
            => RuleContent -> ClientOptions -> String
            -> IO (Maybe (a, EM.EnumMap FactionId SavePart))
restoreGame corule clientOptions prefix = do
  -- Create user data directory and copy files, if not already there.
  dataDir <- appDataDir
  tryCreateDir dataDir
  path <- savePath corule prefix
  -- If the savefile exists but we get IO or decoding errors,
  -- we show them and restore the previous savefile or, if that fails, too,
  -- start a new game. If the savefile was randomly corrupted or made
  -- read-only, that should solve the problem.
  -- OTOH, serious IO problems (e.g. failure to create a user data directory)
  -- terminate the program with an exception.
  res <- Ex.try $ readNewestSave (rexeVersion corule) path
  case res of
    Left e -> do
      moveAside <- bkpAllSaves corule clientOptions
      tellRestoreFailed (if moveAside
                         then "What could not be read has been moved aside."
                         else "") e
      return Nothing
    Right (Nothing, mgame) -> return mgame
    Right (Just e, mgame) -> do
      tellRestoreFailed ("The unreadable file has been moved aside"
                         <+> "and the previous savefile is restored instead.") e
      return mgame

-- | Read the save file or, where it is missing or can't be read, the previous
-- one. The file that can't be read is moved aside, to 'unreadablePath', once
-- the previous one is read, so that the next save cycle doesn't replace the
-- previous one with it, and its error is returned beside the save. Where the
-- previous one is missing or can't be read either, the error is thrown.
readNewestSave :: Binary a
               => Version -> FilePath
               -> IO ( Maybe Ex.SomeException
                     , Maybe (a, EM.EnumMap FactionId SavePart) )
readNewestSave vExe path = do
  let readPrevious = readSave vExe $ previousPath path
  newest <- Ex.try $ readSave vExe path
  case newest of
    Right Nothing -> (Nothing,) <$> readPrevious
    Right mgame -> return (Nothing, mgame)
    Left e -> do
      previous <- readPrevious
                  `Ex.catch` \(_ :: Ex.SomeException) -> return Nothing
      when (isNothing previous) $ Ex.throwIO e
      renameFile path $ unreadablePath path
      return (Just e, previous)

-- | Read a save file, if it exists, of a version compatible with the one
-- given, and decode the server's part, failing where any of it fails.
readSave :: Binary a
         => Version -> FilePath
         -> IO (Maybe (a, EM.EnumMap FactionId SavePart))
readSave vExe1 path = do
  saveExists <- doesFileExist path
  if not saveExists then return Nothing else do
    -- The parts are left undecoded until the version is checked, since
    -- another version may lay them out differently.
    (vExe2, parts) <- strictDecodeEOF path
    if compatibleVersion vExe1 vExe2
    then do
      let !(serPart, cliParts) = parts
      s <- decodePart serPart
      return $ Just (s, cliParts)
    else do
      let msg = "Savefile" <+> T.pack path
                <+> "from an incompatible version"
                <+> T.pack (showVersion vExe2)
                <+> "detected while trying to restore"
                <+> T.pack (showVersion vExe1)
                <+> "game."
      fail $ T.unpack msg

-- | Decode a client's part of a saved game or tell why that fails, moving no
-- file aside: the files are the server's, a client may run on another computer,
-- and several clients that fail at once would all move the same files.
-- The previous save is not tried, since the server already runs on its
-- part of this one. So a client of a resumed game then ends the run, and the
-- server moves the files aside as after any crash, while one of a new game goes
-- on.
restorePart :: Binary a => SavePart -> IO (Maybe a)
restorePart part = do
  res <- Ex.try $ decodePart part
  case res of
    Left e -> do
      tellRestoreFailed "" e
      return Nothing
    Right a -> return $ Just a

tellRestoreFailed :: Text -> Ex.SomeException -> IO ()
tellRestoreFailed remedy e =
  delayPrint $ "Restore failed." <+> remedy
               <+> "The error message is:"
               <+> (T.unwords . T.lines) (tshow e)

-- Minor version discrepancy permitted.
compatibleVersion :: Version -> Version -> Bool
compatibleVersion v1 v2 = take 3 (versionBranch v1) == take 3 (versionBranch v2)

delayPrint :: Text -> IO ()
delayPrint t = do
  smgen <- SM.newSMGen
  let (delay, _) = nextRandom 10000 smgen
  threadDelay $ 100 * delay  -- try not to interleave saves with other clients
  T.hPutStr stdout $! t <> "\n"  -- hPutStrLn not atomic enough
  hFlush stdout

gameShortName :: RuleContent -> String
gameShortName corule = case words $ rtitle corule of
  w : _ -> w
  _ -> "Game"

saveName :: RuleContent -> String
saveName corule = gameShortName corule ++ ".sav"

-- | The file the save cycles of a prefix are written to.
savePath :: RuleContent -> String -> IO FilePath
savePath corule prefix = do
  dataDir <- appDataDir
  return $! dataDir </> "saves" </> prefix <> saveName corule

-- | The refusal to play on saves that another instance of the game holds
-- the lock on, with the options of the game refused and what to tell
-- the player.
data SavesInUse = SavesInUse ClientOptions Text

instance Show SavesInUse where
  show (SavesInUse _ t) = T.unpack t

instance Ex.Exception SavesInUse

-- | Run a game while holding the lock on the saves of its prefix, or, where
-- another instance of the game holds it, fail with 'SavesInUse', since each
-- instance would replace the saves of the other. A benchmark neither restores
-- a save nor saves by itself, so that many can run at once. A save
-- that the player asks for in one is written all the same, although no lock
-- is held, as intended.
withSavesLocked :: RuleContent -> ClientOptions -> IO a -> IO a
withSavesLocked corule =
  lockSaves corule " start this one with a different --savePrefix."

-- | Where the configuration file replaced the command line, whose options
-- are the first given, run a game while holding also the lock on the saves
-- of the prefix that the options in use, the second ones, name, unless
-- it is the lock held already.
withOverrideLocked :: RuleContent -> ClientOptions -> ClientOptions
                   -> IO a -> IO a
withOverrideLocked corule cmdlineOptions clientOptions
  | not (sbenchmark cmdlineOptions)
    && ssavePrefix clientOptions == ssavePrefix cmdlineOptions = id
  | otherwise = lockSaves corule
      (", since overrideCmdline in" <+> T.pack (rcfgUIName corule)
       <+> "replaces the command line, set a different --savePrefix there.")
      clientOptions

lockSaves :: RuleContent -> Text -> ClientOptions -> IO a -> IO a
lockSaves corule remedy clientOptions game
  | sbenchmark clientOptions = game
  | otherwise = do
    tryCreateDir =<< appDataDir
    path <- savePath corule $ ssavePrefix clientOptions
    tryCreateDir $ takeDirectory path
    maybe (Ex.throwIO $ SavesInUse clientOptions $
             T.pack (gameShortName corule)
             <+> "is already running and using the same savefile."
             <+> "Close the running game first or" <> remedy)
          return
      =<< withLockFile (path <.> "lock") game

-- | The file that keeps the save which the save file given replaced.
previousPath :: FilePath -> FilePath
previousPath path = path <.> "old"

bkpAllSaves :: RuleContent -> ClientOptions -> IO Bool
bkpAllSaves corule clientOptions = do
  let benchmark = sbenchmark clientOptions
      defPrefix = ssavePrefix defClientOptions
      moveAside = not benchmark && ssavePrefix clientOptions == defPrefix
  when moveAside $
    bkpSave =<< savePath corule defPrefix
  return moveAside

-- | Move a save file and the previous one aside, each to its name prefixed
-- with @bkp.@, so that dropping the prefix from both restores them. Where only
-- one of them exists, a file moved aside earlier under the name of the other
-- stays, although it may be of another game, since it may be the only save
-- that still plays.
bkpSave :: FilePath -> IO ()
bkpSave path = do
  present <- filterM doesFileExist [path, previousPath path]
  mapM_ (\p -> renameFile p $ bkpPath p) present

bkpPath :: FilePath -> FilePath
bkpPath path = replaceFileName path $ "bkp." <> takeFileName path

-- | The name that a newest save which can't be read is moved aside to.
-- Under the name 'bkpPath' gives, it and a save that a crash moves aside
-- could replace each other, and it may be sound and only of another version.
unreadablePath :: FilePath -> FilePath
unreadablePath path =
  replaceFileName path $ "unreadable." <> takeFileName path
