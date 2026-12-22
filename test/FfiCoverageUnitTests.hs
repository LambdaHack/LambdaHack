-- | The FFI-coverage battery: each @foreign import javascript@ the wasm
-- build reaches, but for those at the end of this comment, is called at least
-- once with a known input and checked against a known output
-- (@docs/wasm-frontend-unified-plan.md@, 0.3).
--
-- The file-backend cases go through "Game.LambdaHack.Common.File"'s exports,
-- so they run over @WasmFile.hs@ under wasm, against the @localStorage@
-- stub and the real lz-string that @ts-src/run-wasm-test.mjs@ installs, and
-- natively over @HSFile.hs@ in a scratch directory, so that a drift between
-- the backends fails @cabal test@ or @make test-wasm@. The text-encoding
-- cases are native-only, @localStorage@ holding strings rather than bytes,
-- and so are those on the checksum, a full disk and the lock file. The frame
-- and overlay cases are wasm-only: they drive @Wasm.hs@'s @js_submitFrame@
-- and @js_submitOverlays@ through @Wasm.startup@ and 'fdisplay' and read back
-- what the driver's @lhSubmitFrame@ and @lhSubmitOverlays@ stubs recorded. So
-- is the case of the web link, which reads back what the driver's @open@
-- stub recorded. The reactor's exports and the imports only they call, which
-- this command binary cannot exercise, and @js_printScreen@ are covered by
-- @ts-src/run-wasm-game.mjs@, and so is what @js_configure@ sends, which is
-- called here but not checked.
module FfiCoverageUnitTests (ffiCoverageUnitTests) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import qualified Control.Exception as Ex
import qualified Data.Text as T
import           Data.Version (Version, makeVersion)
import           Test.Tasty
import           Test.Tasty.HUnit

import qualified Game.LambdaHack.Common.File as File

#ifdef USE_WASMFILE
import           Data.Binary (encode)
import qualified Data.ByteString.Lazy as LBS
import           Data.Text.Encoding (decodeLatin1)
import           GHC.Wasm.Prim (JSString (..), fromJSString, toJSString)
#else
import qualified Data.ByteString.Char8 as BS
import           GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import           System.Directory
  ( createDirectory
  , createFileLink
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import           System.FilePath ((</>))
import           System.IO (mkTextEncoding)
import           System.IO.Error (isAlreadyExistsError)
import           System.Process (spawnProcess, terminateProcess, waitForProcess)
#endif

#ifdef USE_WASM
import           Game.LambdaHack.Client.UI.Frame
import           Game.LambdaHack.Client.UI.Frontend
  (encodeFrameLayout, layOutFrame, openBrowser)
import           Game.LambdaHack.Client.UI.Frontend.Common (RawFrontend (..))
import           Game.LambdaHack.Client.UI.PointUI (PointUI (..))
import           Game.LambdaHack.Common.Point
import qualified Game.LambdaHack.Common.PointArray as PointArray
import qualified Game.LambdaHack.Definition.Color as Color

import FrontendContractUnitTests (smallScreen, startupUnderTest)
#endif

ffiCoverageUnitTests :: TestTree
ffiCoverageUnitTests = testGroup "ffiCoverageUnitTests" $
  [ testCase "encodeEOF then strictDecodeEOF returns the value saved" $
      withScratch $ \path -> do
        File.encodeEOF (path "roundTrip") version payload
        (v, p) <- File.strictDecodeEOF (path "roundTrip")
        v @?= version
        p @?= payload
  , testCase "doesFileExist is False before a save and True after" $
      withScratch $ \path -> do
        File.doesFileExist (path "exists") >>= (@?= False)
        File.encodeEOF (path "exists") version payload
        File.doesFileExist (path "exists") >>= (@?= True)
  , testCase "renameFile moves the contents and removes the old name" $
      withScratch $ \path -> do
        File.tryWriteFile (path "renameFrom") $ T.pack contents
        File.renameFile (path "renameFrom") (path "renameTo")
        File.readFile (path "renameTo") >>= (@?= contents)
        File.doesFileExist (path "renameFrom") >>= (@?= False)
  , testCase "tryWriteFile returns from a refused write, writing nothing" $
      withScratch $ \path -> do
        File.tryWriteFile (refused path) $ T.pack contents
        File.doesFileExist (refused path) >>= (@?= False)
  , testCase "encodeEOF fails where the write is refused" $
      withScratch $ \path ->
        failsWithIO $ File.encodeEOF (refused path) version payload
  , testCase "renameFile fails where the new name is refused, moving nothing" $
      withScratch $ \path -> do
        File.tryWriteFile (path "renameRefused") $ T.pack contents
        failsWithIO $ File.renameFile (path "renameRefused") (refused path)
        File.readFile (path "renameRefused") >>= (@?= contents)
  , testCase "strictDecodeEOF rejects a file whose EOF marker is damaged" $
      withScratch $ \path -> do
        File.encodeEOF (path "damageSource") version payload
        damageMarker (path "damageSource") (path "damaged")
        -- The undamaged original still decodes, so the rejection below is the
        -- marker's alone.
        (_, p) <- File.strictDecodeEOF (path "damageSource")
        p @?= payload
        r <- Ex.try (File.strictDecodeEOF (path "damaged")
                       :: IO (Version, Payload))
        case r of
          Left (e :: Ex.SomeException) ->
            assertBool ("rejected as corrupted, not otherwise: " ++ show e) $
              "corrupted file" `isInfixOf` show e
          Right _ -> assertFailure "a damaged EOF marker was decoded"
  , testCase "strictDecodeEOF fails on a file that is no save" $
      -- Under wasm lz-string decompresses the first item to null and throws on
      -- the second.
      withScratch $ \path -> forM_ ["damaged", "\x6420"] $ \text -> do
        let file = path $ "notSave" ++ show text
        File.tryWriteFile file $ T.pack text
        r <- Ex.try (File.strictDecodeEOF file :: IO (Version, Payload))
        case r of
          Left (_ :: Ex.SomeException) -> return ()
          Right _ -> assertFailure "a file that is no save was decoded"
  ]
  ++ wasmFileTests
  ++ nativeFileTests
  ++ frontendTests

-- | The stored form of a save, and none natively: under wasm a save is
-- stored as the string its 'String' path stored, so that a save one build
-- makes another loads.
wasmFileTests :: [TestTree]
#ifdef USE_WASMFILE
wasmFileTests =
  [ testCase "a save is stored as the String path stored it" $
      withScratch $ \path -> do
        File.encodeEOF (path "stored") version payload
        stored <- File.readFile (path "stored")
        let t = decodeLatin1 $ LBS.toStrict
                $ encode (version, (encode payload, "OK" :: String))
        expected <- File.compressToUTF16 $ toJSString $ T.unpack t
        stored @?= fromJSString expected
  , testCase "each operation fails where the browser denies the storage" $ do
      let file = "storageDenied/file"
      failsWithIO $ File.doesFileExist file
      failsWithIO $ File.readFile file
      failsWithIO $ File.tryWriteFile file $ T.pack contents
      failsWithIO $ File.renameFile file "ffiCoverage/fromDenied"
      failsWithIO $ File.encodeEOF file version payload
      failsWithIO (File.strictDecodeEOF file :: IO (Version, Payload))
  ]
#else
wasmFileTests = []
#endif

-- | The text encoding of native files, the checksum in native saves, the
-- temporary file left on a full disk and the lock on the saves, and none under
-- wasm, where @localStorage@ holds strings rather than bytes, lz-string adds no
-- checksum, an item is written at once and the page takes the lock.
nativeFileTests :: [TestTree]
#ifdef USE_WASMFILE
nativeFileTests = []
#else
nativeFileTests =
  [ testCase "tryWriteFile writes whole a text the locale encoding lacks" $
      withScratch $ \path -> withLocaleEncoding "CP1251" $ do
        File.tryWriteFile (path "cp1251") $ T.pack notInCP1251
        File.readFile (path "cp1251") >>= (@?= notInCP1251)
  , testCase "readFile reads a file earlier versions wrote in a code page" $
      withScratch $ \path -> withLocaleEncoding "CP1252" $ do
        BS.writeFile (path "cp1252") $ BS.pack "In\xE9s"
        File.readFile (path "cp1252") >>= (@?= "In\xE9s")
  , testCase "strictDecodeEOF rejects a save with a wrong checksum" $
      withScratch $ \path -> do
        File.encodeEOF (path "checksumSource") version payload
        bytes <- BS.readFile $ path "checksumSource"
        -- The marker, its length before it, follows zlib's data, which ends
        -- in the checksum.
        let marker = BS.pack "\0\0\0\0\0\0\0\2OK"
        case BS.unsnoc =<< BS.stripSuffix marker bytes of
          Just (rest, c) ->
            BS.writeFile (path "checksum")
            $ BS.concat [ rest
                        , BS.singleton $ if c == 'X' then 'Y' else 'X'
                        , marker ]
          Nothing -> assertFailure "the save does not end in the EOF marker"
        r <- Ex.try $ do
          (_, p) <- File.strictDecodeEOF (path "checksum")
          Ex.evaluate (p :: Payload)
        case r of
          Left (_ :: Ex.SomeException) -> return ()
          Right _ -> assertFailure "a save with a wrong checksum was decoded"
  , testCase "encodeEOF leaves no temporary file on a full disk" $
      withScratch $ \path -> do
        createFileLink "/dev/full" $ path "full.tmp"
        -- Too long for the handle's buffer, so that the write fails before the
        -- file is closed.
        let noise = take 100000 $ iterate (\n -> n * 75 `mod` 65537) 1 :: [Int]
        failsWithIO $ File.encodeEOF (path "full") version noise
        listDirectory (path "") >>= (@?= [])
  , testCase "withLockFile runs nothing while the lock is held, then runs" $
      withScratch $ \path -> do
        let lock :: IO a -> IO (Maybe a)
            lock = File.withLockFile (path "lock")
        lock (lock $ return ()) >>= (@?= Just Nothing)
        -- Released when the action ends and when it fails.
        lock (return ()) >>= (@?= Just ())
        r <- Ex.try $ lock $ Ex.throwIO $ userError "failed"
        either (\(_ :: Ex.IOException) -> return ())
               (\(_ :: Maybe ()) -> assertFailure "the failure was lost") r
        lock (return ()) >>= (@?= Just ())
  , testCase "a program started while the lock is held does not keep it" $
      withScratch $ \path -> do
        -- As the browser the game opens for a link may outlive the game.
        let lock :: IO a -> IO (Maybe a)
            lock = File.withLockFile (path "lockChild")
        mchild <- lock $ spawnProcess "sleep" ["60"]
        relocked <- lock $ return ()
        forM_ mchild $ \child -> do
          terminateProcess child
          void $ waitForProcess child
        relocked @?= Just ()
  ]

-- | A line of the default UI config before issue #302's fix: code page
-- 1251, Windows' Cyrillic one, has no e-acute.
notInCP1251 :: String
notInCP1251 = "HeroName_2 = (\"In\xE9s Galenti\", \"she\")"

-- | Run an action with the locale encoding, which each new handle takes,
-- set to the one named, as Windows sets it to a code page.
withLocaleEncoding :: String -> IO a -> IO a
withLocaleEncoding name act = do
  enc <- mkTextEncoding name
  Ex.bracket (getLocaleEncoding <* setLocaleEncoding enc)
             setLocaleEncoding (const act)
#endif

-- | The frame and overlay cases, and none natively, where no wasm frontend is
-- linked. Kept a binding of its own, as @GameSpec.hs@ keeps @sdlFontsetTests@,
-- so that the argument of 'testGroup' is the same shape in both builds.
frontendTests :: [TestTree]
#ifdef USE_WASM
frontendTests = [submitFrameTest, submitOverlaysTest, openBrowserTest]
#else
frontendTests = []
#endif

type Payload = (Int, String, [Int])

-- | A save with a character outside Latin-1, whose encoded bytes
-- @WasmFile.hs@ carries as Latin-1 characters before compressing.
payload :: Payload
payload = (42, "save \x1F600 here", [1 .. 100])

version :: Version
version = makeVersion [0, 3]

contents :: String
contents = "renamed contents"

-- | Run a case's file operations in a fresh scratch space, naming each file
-- through the function given: natively a temporary directory, removed
-- afterwards; under wasm a key prefix, the backend there being the
-- driver's in-memory @localStorage@, so each case names its files apart.
withScratch :: ((String -> FilePath) -> IO a) -> IO a
#ifdef USE_WASMFILE
withScratch k = k ("ffiCoverage/" ++)
#else
withScratch k = do
  tmp <- getTemporaryDirectory
  Ex.bracket (fresh tmp (0 :: Int)) removeDirectoryRecursive (k . (</>))
 where
  fresh tmp n = do
    let dir = tmp </> ("LambdaHack-ffiCoverage-" ++ show n)
    r <- Ex.try (createDirectory dir) :: IO (Either Ex.IOException ())
    case r of
      Right () -> return dir
      Left e | isAlreadyExistsError e -> fresh tmp (n + 1)
             | otherwise -> Ex.throwIO e
#endif

-- | Check that a file operation fails with an exception the game catches.
failsWithIO :: IO a -> IO ()
failsWithIO act = do
  r <- Ex.try $ void act
  case r of
    Left (_ :: Ex.IOException) -> return ()
    Right () -> assertFailure "no exception"

-- | A file name the backend refuses to write: natively one in a directory
-- that does not exist; under wasm a key under the prefix the driver's
-- @localStorage@ refuses with the error a full browser storage throws.
refused :: (String -> FilePath) -> FilePath
#ifdef USE_WASMFILE
refused path = "quotaExceeded/" ++ path "refused"
#else
refused path = path "absent" </> "refused"
#endif

-- | Copy an 'File.encodeEOF' save to a new name with the last character of
-- its @OK@ EOF marker changed, so that the copy decodes structurally and
-- only the marker check can reject it.
damageMarker :: FilePath -> FilePath -> IO ()
#ifdef USE_WASMFILE
damageMarker from to = do
  raw <- File.readFile from
  plain <- fromJSString <$> File.decompressFromUTF16 (toJSString raw)
  case reverse plain of
    'K' : rest -> do
      damaged <- File.compressToUTF16 $ toJSString $ reverse $ 'X' : rest
      -- Under wasm 'File.tryWriteFile' stores its text as the item itself.
      File.tryWriteFile to $ T.pack $ fromJSString damaged
    _ -> assertFailure "the save does not end in the EOF marker"
#else
damageMarker from to = do
  bytes <- BS.readFile from
  case BS.unsnoc bytes of
    Just (rest, 'K') -> BS.writeFile to $ BS.snoc rest 'X'
    _ -> assertFailure "the save does not end in the EOF marker"
#endif

#ifdef USE_WASM
-- | @Wasm.hs@'s @js_submitFrame@, reached through @Wasm.startup@ and
-- 'fdisplay': the driver's @lhSubmitFrame@ stub records one call per frame,
-- with the screen's width and height and the cell word it reads at the
-- address given, which matches the fixture only at the frame's first cell.
submitFrameTest :: TestTree
submitFrameTest =
  testCase "js_submitFrame passes each frame's address and size, once" $ do
    let cell = Color.attrChar2ToW32 Color.BrRed
        frameOf c =
          let blank = blankSingleFrame smallScreen
          in blank {singleArray =
                      singleArray blank PointArray.// [(Point 0 0, cell c)]}
    rf <- startupUnderTest smallScreen
    n <- js_frameCount
    fdisplay rf $ frameOf 'A'
    fdisplay rf $ frameOf 'B'
    js_frameCount >>= (@?= n + 2)
    forM_ (zip [n ..] "AB") $ \(i, c) -> do
      js_frameWidth i >>= (@?= 7)
      js_frameHeight i >>= (@?= 3)
      js_frameFirstCell i >>= (@?= fromEnum (Color.attrCharW32 $ cell c))

-- | What the driver's @lhSubmitFrame@ stub recorded, call by call.
foreign import javascript unsafe "globalThis.lhSubmitFrameCalls.length"
  js_frameCount :: IO Int

foreign import javascript unsafe "globalThis.lhSubmitFrameCalls[$1].w"
  js_frameWidth :: Int -> IO Int

foreign import javascript unsafe "globalThis.lhSubmitFrameCalls[$1].h"
  js_frameHeight :: Int -> IO Int

foreign import javascript unsafe "globalThis.lhSubmitFrameCalls[$1].first"
  js_frameFirstCell :: Int -> IO Int

-- | @Wasm.hs@'s @js_submitOverlays@, reached as the frame case reaches
-- @js_submitFrame@: the driver's @lhSubmitOverlays@ stub records no call
-- for a frame without overlays and one for a frame with them, made before
-- that frame's, with the screen's width and the words it reads
-- at the address given, which are those 'encodeFrameLayout' writes.
submitOverlaysTest :: TestTree
submitOverlaysTest =
  testCase "js_submitOverlays passes a frame's overlays, before the frame" $ do
    let blank = blankSingleFrame smallScreen
        line = map $ Color.attrChar2ToW32 Color.BrRed
        overlaid = blank { singlePropOverlay = [(PointUI 2 1, line "ab")]
                         , singleSquareOverlay = [(PointUI 0 0, line "s")]
                         , singleMonoOverlay = [(PointUI 3 2, line "m")] }
        expected = map fromEnum $ encodeFrameLayout $ layOutFrame 7 overlaid
    rf <- startupUnderTest smallScreen
    n <- js_overlaysCount
    frames <- js_frameCount
    fdisplay rf blank
    js_overlaysCount >>= (@?= n)
    fdisplay rf overlaid
    js_overlaysCount >>= (@?= n + 1)
    js_overlaysWidth n >>= (@?= 7)
    js_overlaysFramesBefore n >>= (@?= frames + 1)
    len <- js_overlaysLength n
    mapM (js_overlaysWord n) [0 .. len - 1] >>= (@?= expected)

-- | What the driver's @lhSubmitOverlays@ stub recorded, call by call.
foreign import javascript unsafe "globalThis.lhSubmitOverlaysCalls.length"
  js_overlaysCount :: IO Int

foreign import javascript unsafe "globalThis.lhSubmitOverlaysCalls[$1].w"
  js_overlaysWidth :: Int -> IO Int

foreign import javascript unsafe
  "globalThis.lhSubmitOverlaysCalls[$1].frames"
  js_overlaysFramesBefore :: Int -> IO Int

foreign import javascript unsafe
  "globalThis.lhSubmitOverlaysCalls[$1].words.length"
  js_overlaysLength :: Int -> IO Int

foreign import javascript unsafe
  "globalThis.lhSubmitOverlaysCalls[$1].words[$2]"
  js_overlaysWord :: Int -> Int -> IO Int

-- | @Wasm.hs@'s @js_open@: the driver's @open@ stub records the address, and
-- returns a window that names its opener, or null as a browser that blocks it.
openBrowserTest :: TestTree
openBrowserTest =
  testCase "openBrowser opens a page and tells whether it was let to" $ do
    openBrowser "http://example.org/a?b" >>= (@?= True)
    fromJSString <$> js_openedLast >>= (@?= "http://example.org/a?b null")
    openBrowser "blocked:a" >>= (@?= False)

-- | The address the driver's @open@ stub was last given and, once opened,
-- what the opener of the window is.
foreign import javascript unsafe
  "(({url, w}) => `${url} ${w.opener}`)(globalThis.openCalls.at(-1))"
  js_openedLast :: IO JSString
#endif
