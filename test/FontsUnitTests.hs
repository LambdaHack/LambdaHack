-- | Tests of the scale the command line's @--allFontsScale@ sets, of
-- 'resolveFonts', the fonts every frontend that draws with fonts takes
-- from the client options, of 'hasAuxiliaryFonts', which the UI asks,
-- of 'validateFonts', which checks the config file's fonts at its load,
-- and of 'validateFullscreenFit', which checks SDL's fullscreen picture;
-- the case of what the page is handed of the fonts; and the freshness
-- case for the file in @ts-src/src/generated/@ that pins the browser's
-- copies of 'calculateFontScale' and of the rounding of 'resolveFonts'
-- (@docs/wasm-frontend-unified-plan.md@, B.24).
module FontsUnitTests (fontsUnitTests) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import Data.Either (isLeft)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult)
import Test.Tasty
import Test.Tasty.HUnit

import           Game.LambdaHack.Client.UI.Frontend
  ( ChosenFont (..)
  , ChosenFonts (..)
  , hasAuxiliaryFonts
  , resolveFonts
  , validateFonts
  , validateFullscreenFit
  )
import           Game.LambdaHack.Client.UI.Frontend.Fonts
  (calculateFontScale, resolveScalableMapFont)
import           Game.LambdaHack.Client.UI.UIOptions
import           Game.LambdaHack.Client.UI.UIOptionsParse (mkUIOptions)
import           Game.LambdaHack.Common.ClientOptions
import           Game.LambdaHack.Common.Misc
import qualified Game.LambdaHack.Content.RuleKind as RK
import           Game.LambdaHack.Server (ServerOptions (..), serverOptionsPI)

import qualified Content.RuleKind

#ifndef USE_BROWSER
import FreshnessCase (freshnessCase, jsonDocument, jsonObject)
#endif

#ifdef USE_WASM
import GHC.Wasm.Prim (JSString (..), fromJSString)

import qualified Game.LambdaHack.Client.UI.Frontend.Wasm as Wasm

import FrontendContractUnitTests (smallScreen)
#endif

fontsUnitTests :: TestTree
fontsUnitTests = testGroup "fontsUnitTests" $
  [ testCase "the command line refuses a scale not positive and finite" $
      filter (isJust . commandLineScale) ["0", "-1", "NaN", "Infinity"] @?= []
  , testCase "the command line takes a positive scale" $
      commandLineScale "1.5" @?= Just (Just 1.5)
  , testCase "at scale 1 the map font is the bitmap one, at its own size" $
      mapFont options @?= Right ("b.fon", 0)
  , testCase "at scale 1 without a bitmap font it is the scalable one" $
      mapFont (withFontset fontset {fontMapBitmap = ""} options)
        @?= Right ("s.ttf", 16)
  , testCase "at another scale it is the scalable one, scaled" $
      mapFont options {sallFontsScale = Just 1.5} @?= Right ("s.ttf", 24)
  , testCase "the scalable map font is resolved at its base size" $
      fmap (fmap fileAndSize) (resolveScalableMapFont
        options {sallFontsScale = Just 1.5})
        @?= Right (Just ("s.ttf", 16))
  , testCase "a fontset without a scalable map font resolves to none" $
      resolveScalableMapFont
        (withFontset fontset {fontMapScalable = ""} options)
        @?= Right Nothing
  , testCase "the scalable map font resolver refuses an undefined font" $
      isLeft (resolveScalableMapFont
        options {sfonts = filter ((/= "scalable") . fst) (sfonts options)})
        @? "resolved"
  , testCase "the scalable map font resolver refuses a non-scalable font" $
      isLeft (resolveScalableMapFont
        options {sfonts =
          ("scalable", FontProportional "s.ttf" 16 HintingHeavy)
          : filter ((/= "scalable") . fst) (sfonts options)})
        @? "resolved"
  , testCase "the scalable map font resolver refuses no chosen fontset" $
      isLeft (resolveScalableMapFont options {schosenFontset = Nothing})
        @? "resolved"
  , testCase "fullscreen font scale is limited by the tighter dimension" $
      calculateFontScale (24, 80) (16, 16) (1080, 1920) @?= 1.5
  , testCase "fullscreen font scale is rounded down to a cell that fits" $
      calculateFontScale (24, 80) (16, 16) (1152, 2048) @?= 1.5
  , testCase "the auxiliary fonts are scaled and rounded as SDL loads them" $
      auxiliary options {sallFontsScale = Just 1.5}
        @?= Right (Just [("p.ttf", 21), ("pb.ttf", 21), ("m.ttf", 16)])
  , testCase "a fontset naming no auxiliary font has none" $
      auxiliary (withFontset fontset { fontPropRegular = ""
                                     , fontPropBold = ""
                                     , fontMono = "" } options)
        @?= Right Nothing
  , testCase "a fontset naming some auxiliary fonts and not all is refused" $
      isLeft (resolveFonts $ withFontset fontset {fontMono = ""} options)
        @? "resolved"
  , testCase "a fontset the config does not define is refused in one line" $
      resolveFonts options {schosenFontset = Just "nosuch"}
        @?= Left "No fontset \"nosuch\" is defined in the config file."
  , testCase "a font the config does not define is refused" $
      isLeft (resolveFonts options {sfonts = filter ((/= "mono") . fst)
                                                    (sfonts options)})
        @? "resolved"
  , testCase "a bitmap-only fontset at another scale is refused in one line" $
      resolveFonts (withFontset fontset {fontMapScalable = ""} options)
                     {sallFontsScale = Just 1.5}
        @?= Left ("Fontset \"set\" has only a bitmap map font, which"
                  ++ " allFontsScale 1.5 cannot scale.")
  , testCase "a scale rounding the map font below 1 is refused in one line" $
      resolveFonts options {sallFontsScale = Just 0.01}
        @?= Left ("Font \"scalable\" at allFontsScale 0.01 is smaller than"
                  ++ " one pixel.")
  , testCase "a scale rounding an auxiliary font below 1 is refused too" $
      resolveFonts options {sallFontsScale = Just 0.04}
        @?= Left ("Font \"mono\" at allFontsScale 0.04 is smaller than"
                  ++ " one pixel.")
  , testCase "no fontset chosen is refused" $
      isLeft (resolveFonts defClientOptions) @? "resolved"
  , testCase "hasAuxiliaryFonts says what resolveFonts resolves" $
      forM_ [ options
            , withFontset fontset { fontPropRegular = ""
                                  , fontPropBold = ""
                                  , fontMono = "" } options ] $ \o ->
        Right (hasAuxiliaryFonts o)
          @?= fmap (isJust . cfAuxiliary) (resolveFonts o)
  , testCase "validateFonts finds no offence in the shipped config" $ do
      shipped <- shippedOptions
      validateFonts shipped @?= []
  , testCase "validateFonts: a fontset naming an undefined font" $
      assertWithFontset square {fontMapBitmap = "y"} []
        ["Fontset \"x\" names font \"y\", which is not defined in [fonts]."]
  , testCase "validateFonts: some auxiliary fonts but not all" $
      assertWithFontset square {fontMono = "dejavuMono"} []
        [ "Fontset \"x\" names some auxiliary fonts but not all three of"
          <> " fontPropRegular, fontPropBold and fontMono." ]
  , testCase "validateFonts: no map font" $
      assertWithFontset square {fontMapScalable = "", fontMapBitmap = ""} []
        [ "Fontset \"x\" names no map font: it needs fontMapScalable or"
          <> " fontMapBitmap." ]
  , testCase "validateFonts: a slot holding the wrong kind of font" $
      assertWithFontset square {fontMapBitmap = "y"}
                        [("y", FontProportional "p.ttf" 16 HintingHeavy)]
        [ "Fontset \"x\" names \"y\" as its fontMapBitmap, but \"y\" is"
          <> " a FontProportional." ]
  , testCase "validateFonts: allFontsScale not positive and finite" $ do
      shipped <- shippedOptions
      validateFonts shipped {uAllFontsScale = 0}
        @?= ["allFontsScale is 0, but it must be a positive finite number."]
      forM_ [-1, 0 / 0, 1 / 0] $ \d ->
        length (validateFonts shipped {uAllFontsScale = d}) @?= 1
  , testCase "validateFonts: chosenFontset naming no fontset" $ do
      shipped <- shippedOptions
      validateFonts shipped {uChosenFontset = "x"}
        @?= ["chosenFontset is \"x\", which is not a fontset in [fontsets]."]
  , testCase "validateFonts: a font whose size is not positive" $
      assertWithFontset square [("y", FontMonospace "m.ttf" 0 HintingHeavy)]
        ["Font \"y\" has size 0, but a font's size must be positive."]
  -- Pictures of the 80x24 grid in SDL fullscreen, each SDL's viewport times
  -- its renderer scale, a whole number.
  , testCase "validateFullscreenFit: cells of 24 at 1920x1080 fill it" $
      fullscreenFit True (1920, 576) (1920, 1080) @?= []
  , testCase "validateFullscreenFit: cells of 12 at 1024x768 fill it" $
      fullscreenFit True (960, 288) (1024, 768) @?= []
  , testCase "validateFullscreenFit: cells of 16 at 1920x1080 do not fill it" $
      fullscreenFit True (1280, 384) (1920, 1080)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels in cells of 16,"
              <> " leaves the output of 1920x1080 pixels unfilled: cells of 18"
              <> " would fit." ]
  , testCase "validateFullscreenFit: cells of 16 at 1024x768 exceed it" $
      fullscreenFit True (1280, 384) (1024, 768)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels, exceeds"
              <> " the output of 1024x768 pixels." ]
  -- The cells of 10 of 8x8xb at 1920x1080, which SDL enlarges twice.
  , testCase "validateFullscreenFit: only a bitmap font may leave it unfilled" $
      do
        fullscreenFit False (1600, 480) (1920, 1080) @?= []
        fullscreenFit True (1600, 480) (1920, 1080)
          @?= [ "The fullscreen picture, drawn at 1600x480 pixels in cells"
                <> " of 20, leaves the output of 1920x1080 pixels unfilled:"
                <> " cells of 22 would fit." ]
  , testCase "validateFullscreenFit: a pixel over the output exceeds it" $ do
      fullscreenFit True (1280, 384) (1279, 720)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels, exceeds"
              <> " the output of 1279x720 pixels." ]
      fullscreenFit True (1280, 384) (1280, 383)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels, exceeds"
              <> " the output of 1280x383 pixels." ]
  ]
  ++ payloadTests
  ++ freshnessTests
 where
  commandLineScale d =
    sallFontsScale . sclientOptions
      <$> getParseResult (execParserPure defaultPrefs serverOptionsPI
                                         ["--allFontsScale=" ++ d])
  fileAndSize ChosenFont{..} = (cfFile, cfSize)
  mapFont = fmap (fileAndSize . cfMap) . resolveFonts
  auxiliary = fmap (fmap (\(p, b, m) -> map fileAndSize [p, b, m])
                    . cfAuxiliary) . resolveFonts
  withFontset fs o = o {sfontsets = [("set", fs)]}
  fullscreenFit = validateFullscreenFit (80, 24)
  -- The shipped config with fontset @x@ and the fonts given added has
  -- the offences given.
  assertWithFontset fs fonts offences = do
    shipped <- shippedOptions
    validateFonts shipped { uFonts = uFonts shipped ++ fonts
                          , uFontsets = uFontsets shipped ++ [("x", fs)] }
      @?= offences
  -- A fontset of the shipped config's map fonts and no auxiliary one.
  square = FontSet { fontMapScalable = "16x16xwScalable"
                   , fontMapBitmap = "16x16xwBitmap"
                   , fontPropRegular = ""
                   , fontPropBold = ""
                   , fontMono = "" }

-- | The shipped config, as the game parses it, under @--benchmark@, which
-- reads no config file of the player's.
shippedOptions :: IO UIOptions
shippedOptions =
  mkUIOptions (RK.makeData Content.RuleKind.standardRules)
              defClientOptions {sbenchmark = True}

fontset :: FontSet
fontset = FontSet { fontMapScalable = "scalable"
                  , fontMapBitmap = "bitmap"
                  , fontPropRegular = "prop"
                  , fontPropBold = "bold"
                  , fontMono = "mono" }

options :: ClientOptions
options = defClientOptions
  { schosenFontset = Just "set"
  , sallFontsScale = Just 1.0
  , sfontsets = [("set", fontset)]
  , sfonts = [ ("scalable", FontMapScalable "s.ttf" 16 HintingHeavy 2)
             , ("bitmap", FontMapBitmap "b.fon" 1)
             , ("prop", FontProportional "p.ttf" 14 HintingLight)
             , ("bold", FontProportional "pb.ttf" 14 HintingLight)
             , ("mono", FontMonospace "m.ttf" 11 HintingHeavy) ]
  }

-- | What @Wasm.hs@'s startup hands the page of the fonts, read back from the
-- @lhConfigure@ stub of @ts-src/run-wasm-test.mjs@: their sizes as the config
-- file gives them, whatever the scale, the page scaling them. None in a native
-- build.
payloadTests :: [TestTree]
#ifdef USE_WASM
payloadTests =
  [ testCase "the page is handed the fonts' sizes unscaled" $ do
      void $ Wasm.startup smallScreen options {sallFontsScale = Just 1.5}
      fromJSString <$> js_configuredLast >>=
        (@?= "{\"allFontsScale\":1.5,\"fonts\":"
             ++ "{\"propRegular\":{\"file\":\"p.ttf\",\"size\":14},"
             ++ "\"propBold\":{\"file\":\"pb.ttf\",\"size\":14},"
             ++ "\"mono\":{\"file\":\"m.ttf\",\"size\":11}}}") ]

foreign import javascript unsafe
  "JSON.stringify(globalThis.lhConfigureCalls.at(-1).payload)"
  js_configuredLast :: IO JSString
#else
payloadTests = []
#endif

-- | The freshness case for the table pinning the browser's copies of
-- 'calculateFontScale' and of the rounding of 'resolveFonts'. None in a browser
-- build, which runs under @make test-wasm@, away from the file.
freshnessTests :: [TestTree]
#ifndef USE_BROWSER
freshnessTests = [freshnessCase source "font-scale.json" fontScaleJson]

source :: FilePath
source = "FontsUnitTests.hs"

-- | The table. Its @fits@ are grids, cells at scale 1 and screens, each with
-- the scale 'calculateFontScale' gives: the game's grid and cell on the screens
-- of @make smokeSdl@, on others that bind by width or by height, two of them
-- a pixel short of a larger cell, and on one without room for a cell of two
-- pixels; another grid; and cells of 18 pixels, whose scale is no binary
-- fraction, and of 22, where the rounding of a double costs a cell that would
-- fit, so that the order of the operations shows. Its @sizes@ are the sizes of
-- the shipped auxiliary fonts at scales that leave a half to round, to either
-- side, and at others, each with the size 'resolveFonts' gives.
fontScaleJson :: Text
fontScaleJson =
  jsonDocument source [("fits", map fitRow fits), ("sizes", map sizeRow sizes)]
 where
  fits = [ (80, 24, 16, width, height)
         | (width, height) <- [ (1920, 1080), (1024, 768), (2048, 1152)
                              , (1366, 768), (3840, 2160), (1080, 1920)
                              , (1919, 1080), (1920, 575), (1920, 576)
                              , (159, 1080) ] ]
         ++ [ (10, 3, 16, 1920, 1080), (80, 24, 18, 1920, 1080)
            , (80, 24, 22, 2400, 1350) ]
  fitRow (cols, rows, cellSize, width, height) =
    jsonObject
      [ ("cols", tshow cols), ("rows", tshow rows)
      , ("cellSize", tshow cellSize)
      , ("width", tshow width), ("height", tshow height)
      , ("scale", tshow $ calculateFontScale (rows, cols) (cellSize, cellSize)
                                             (height, width)) ]
  sizes = [ (size, scale) | size <- [13 .. 16]
                          , scale <- [0.5, 0.75, 1, 1.1, 1.25, 1.5, 2.25] ]
  sizeRow (size, scale) =
    jsonObject [ ("size", tshow size), ("scale", tshow scale)
               , ("scaled", tshow $ scaledBy scale size) ]
  scaledBy scale size =
    let prop = ("prop", FontProportional "p.ttf" size HintingLight)
    in either error (maybe 0 (\(font, _, _) -> cfSize font) . cfAuxiliary)
       $ resolveFonts options { sallFontsScale = Just scale
                              , sfonts = prop : sfonts options }
#else
freshnessTests = []
#endif
