-- | The cases on the sample game's content, whose map is 80 wide: whole games
-- through @tieKnot@, and the determinism goldens, which build frames on that
-- content and play its games. They are a test executable of their own because
-- the t'Game.LambdaHack.Common.Point.Point' 'Enum' width is one value per
-- process, set here once, before anything is built, as @tieKnot@ sets it at
-- a game's startup, while the cases on the stub content, 4 wide, run under
-- @test/Spec.hs@.
module Main (main) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import Test.Tasty
import Test.Tasty.HUnit

import           Game.LambdaHack.Common.Point (setSpeedupHackXSize)
import qualified Game.LambdaHack.Content.RuleKind as RK

import qualified Content.RuleKind

import DeterminismGoldenUnitTests

import Game.LambdaHack.Client.UI.Msg (MsgClassShowAndSave(..))
import qualified Game.LambdaHack.Client.UI.Msg as Msg

#ifndef USE_BROWSER
import qualified Data.Text as T
import           System.IO.Unsafe (unsafePerformIO)

import Game.LambdaHack.Client.UI.UIOptions
import Game.LambdaHack.Client.UI.UIOptionsParse
import Game.LambdaHack.Common.ClientOptions
#endif

main :: IO ()
main = do
  setSpeedupHackXSize $ RK.rWidthMax corule
  defaultMain tests

-- | The sample game's rules.
corule :: RK.RuleContent
corule = RK.makeData Content.RuleKind.standardRules

tests :: TestTree
tests = testGroup "Tests" [ determinismGoldenUnitTests
                          , integrationTests
                          , messageOverrideTests
                          ]

integrationTests :: TestTree
integrationTests = testGroup "integrationTests" $
  -- This drives the real tieKnot, so initUI's chanFrontendIO statically
  -- references Frontend.Wasm under wasm32-wasi (to implement its "otherwise"
  -- branch) even though --frontendNull means nullStartup runs instead at
  -- runtime. That reference used to make this test fail to instantiate under
  -- `make test-wasm`'s plain wasmtime, since Frontend.Wasm needs GHC's JSFFI
  -- glue merely to be linked in, whether or not it's actually called. Works now
  -- that test-wasm runs the binary through run-wasm-test.mjs, which supplies
  -- that glue via Node.
  [ testCase "Null frontend; 5 frames" $ do
      let seed = "SMGen 131 141"
          args = words "--dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendNull --benchmark --stopAfterFrames 5 --automateAll --keepAutomated --gameMode crawl"
                 ++ [ "--setDungeonRng", seed, "--setMainRng", seed]
      void $ playGame args
  ]
  ++ sdlFontsetTests

-- | One SDL init-and-quit case per fontset, and none in a browser build,
-- which has no SDL frontend to initialize. Kept a binding of its own rather
-- than spliced into the list above, so that the argument of `testGroup` is
-- the same shape in both builds.
sdlFontsetTests :: [TestTree]
#ifndef USE_BROWSER
sdlFontsetTests =
  let uiOptions = unsafePerformIO $ mkUIOptions corule defClientOptions
      testFontset :: Int -> String -> TestTree
      testFontset n fontsetName =
        testCase ("SDL frontend; init only; " ++ fontsetName ++ " fontset") $ do
          -- This test only works when run from the same directory that the
          -- .cabal file is in. And this is what Debian needs, so OK. The hacky
          -- log priority 0 tells SDL frontend to init and quit at once, for
          -- testing on CIs without graphics access.
          let seed = "SMGen " ++ show (13 + 2 * n) ++ " " ++ show (15 + 4 * n)
              args2 = words "--dbgMsgSer --logPriority 0 --newGame 3 --maxFps 100000 --benchmark --stopAfterFrames 5 --automateAll --keepAutomated --gameMode battle"
                      ++ [ "--setDungeonRng", seed, "--setMainRng", seed
                         , "--fontset", fontsetName ]
          void $ playGame args2
  in zipWith testFontset [0..] $ map (T.unpack . fst) $ uFontsets uiOptions
#else
sdlFontsetTests = []
#endif

messageOverrideTests :: TestTree
messageOverrideTests = testGroup "message interruption overrides"
  [ testCase "running uses the first matching prefix" $ do
      let heard = MsgClassShowAndSave MsgHeardOutside
      assertBool "heard events interrupt by default"
        $ not $ Msg.interruptsRunning heard
      assertBool "an exact prefix overrides the default"
        $ Msg.interruptsRunningWith [("MsgHeardOutside", True)] heard
      assertBool "the first matching prefix wins"
        $ not $ Msg.interruptsRunningWith
            [("MsgHeard", False), ("MsgHeardOutside", True)] heard
  , testCase "resting keeps exceptions and accepts explicit overrides" $ do
      let heard = MsgClassShowAndSave MsgHeardOutside
          swap = MsgClassShowAndSave MsgPointmanSwap
      assertBool "running override flows to a normal resting class"
        $ Msg.disturbsRestingWith [("MsgHeardOutside", True)] [] heard
      assertBool "pointman swap remains a resting exception"
        $ not $ Msg.disturbsRestingWith [("MsgPointmanSwap", True)] [] swap
      assertBool "an explicit resting override beats the exception"
        $ Msg.disturbsRestingWith [] [("MsgPointmanSwap", True)] swap
  ]
