-- | The main source code file of LambdaHack the game.
-- Module "TieKnot" is separated to make it usable in tests.
module Main
  ( main
  ) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import           Control.Concurrent.Async
import qualified Control.Exception as Ex
import qualified GHC.IO.Encoding as SIO
import qualified Options.Applicative as OA
import           System.Environment (getArgs)
import qualified System.IO as SIO

#ifndef USE_BROWSER
import qualified GHC.IO.Handle
import           System.Exit (exitFailure)
import           System.FilePath

import Game.LambdaHack.Client (showMessageBox)
import Game.LambdaHack.Common.File (tryCreateDir)
import Game.LambdaHack.Common.Misc
import Game.LambdaHack.Common.Save (SavesInUse (..))
#endif

#ifdef USE_WASM
import System.Exit (ExitCode (..))
#endif

import Game.LambdaHack.Server (serverOptionsPI)

import TieKnot

-- | Parse commandline options, tie the engine, content and clients knot,
-- run the game and handle exit.
main :: IO ()
main = do
  -- Correct unset or some other too primitive encodings.
  let enc = SIO.localeEncoding
  when (show enc `elem` ["ASCII", "ISO-8859-1", "ISO-8859-2"]) $
    SIO.setLocaleEncoding SIO.utf8
  -- This test is faulty in the browser: it reports the console
  -- is not a terminal, but then we can't open real files to contain
  -- the logs, since the wasm backend has none. It also bloats
  -- the compiled output for no benefit, so disabled there.
#ifndef USE_BROWSER
  -- Special case hack, when the game is started not on a console.
  -- Without this, any attempt to output on stdout crashes a Windows exe
  -- (at least on Windows Vista) launched from the desktop or start menu.
  -- This is very crude and results in the inability to, e.g., process
  -- the output of @--help@ through a unix pipe. However, this should be
  -- effective on all Windows version, without the need to test all.
  isTerminal <- SIO.hIsTerminalDevice SIO.stdout
  -- Until this start is known not to be refused, the files may be those of a
  -- running game, so they are emptied only then, and not if anything was added
  -- to them meanwhile, as when an old config file is moved aside. A start that
  -- takes no lock, a benchmark, @--help@, @--version@ or a mistyped option, is
  -- never refused, so it empties them at once, also those of a running game.
  startLogs <- if isTerminal then return $ return () else do
    dataDir <- appDataDir
    tryCreateDir dataDir
    let redirect file h = do
          fh <- SIO.openFile (dataDir </> file) SIO.AppendMode
          GHC.IO.Handle.hDuplicateTo fh h
          size <- SIO.hFileSize h
          return $ do
            sizeNow <- SIO.hFileSize h
            when (sizeNow == size) $ SIO.hSetFileSize h 0
    startStdout <- redirect "stdout.txt" SIO.stdout
    startStderr <- redirect "stderr.txt" SIO.stderr
    return $ startStdout >> startStderr
#else
  -- Work around display of one character per line in the JS console.
  SIO.hSetBuffering SIO.stderr SIO.LineBuffering
  let startLogs = return ()
#endif
  parsed <- OA.execParserPure OA.defaultPrefs serverOptionsPI <$> getArgs
  -- Bang to fail here, not inside server code, so that savefiles are
  -- not removed, because they are not the source of the failure.
  !serverOptions <- case parsed of
    OA.Success options -> return options
    _ -> startLogs >> OA.handleParseResult parsed  -- exits
  let unwrapEx e = case Ex.fromException e of
        Just (ExceptionInLinkedThread _ ex) -> unwrapEx ex
        _ -> e
  -- Masked, since an exception that ends the game is thrown here twice,
  -- by the wait for the game's thread and by the link to it.
  Ex.mask $ \restore -> do
    resOrEx :: Either Ex.SomeException () <-
      Ex.try $ restore $ void $ tieKnot startLogs serverOptions
    case resOrEx of
      Right () -> return ()
#ifndef USE_BROWSER
      Left ex | Just e@(SavesInUse options msg)
                  <- Ex.fromException $ unwrapEx ex -> do
        SIO.hPrint SIO.stderr e
        SIO.hFlush SIO.stderr
        unless isTerminal $ showMessageBox options "LambdaHack" msg
        exitFailure
#endif
      Left ex -> Ex.throwIO $ unwrapEx ex
                   -- we are in the main thread, so now really exit

#ifdef USE_WASM
-- | Reactor entry point for the wasm32-wasi (browser) build, exported to JS as
-- @lhStart@. Server options are parsed from the argv the WASI host supplies:
-- the browser loader passes the program name and the options the page's URL
-- parameters set, the others sitting at their defaults there, while a Node
-- driver can pass any flags. The build is linked with @-no-hs-main@, so this
-- starts the game: it runs @main@ and catches the @ExitSuccess@ a clean exit
-- through @exitWith@ throws, as @--help@'s does, so that the promise JS gets
-- resolves when the game finishes and rejects otherwise: when it crashes, or
-- exits with a failure, as on an argument its parse refuses.
lhStart :: IO ()
lhStart = main `Ex.catch` \case
  ExitSuccess -> return ()
  e -> Ex.throwIO e

foreign export javascript "lhStart" lhStart :: IO ()
#endif
