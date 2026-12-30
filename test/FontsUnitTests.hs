-- | Tests of the scale the command line's @--allFontsScale@ sets, of
-- 'resolveFonts', the fonts every frontend that draws with fonts takes from the
-- client options, of 'hasAuxiliaryFonts', which the UI asks, of
-- 'validateFonts', which checks the config file's fonts at its load, and of
-- 'validateFullscreenFit', which checks SDL's fullscreen picture.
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

fontsUnitTests :: TestTree
fontsUnitTests = testGroup "fontsUnitTests"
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
  -- Pictures of the 80x24 grid measured in SDL fullscreen under Xvfb, each
  -- SDL's viewport times its renderer scale: letterboxed, as SDL draws with
  -- its integer scale off, and at scale 1 with it on, as in PR #309.
  , testCase "validateFullscreenFit: scale 1.5 at 1920x1080 fills it" $
      -- Also the picture of the scalable font loaded for cells of 24, which
      -- is what fullscreen draws there.
      fullscreenFit True 1.5 (1920, 576) (1920, 1080) @?= []
  , testCase "validateFullscreenFit: scale 0.8 at 1024x768 fills it" $
      fullscreenFit True 0.8 (1279 * 0.8, 383 * 0.8) (1024, 768) @?= []
  , testCase "validateFullscreenFit: scale 1 at 1920x1080 does not fill it" $
      fullscreenFit True 1 (1280, 384) (1920, 1080)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels in cells of 16,"
              <> " leaves the output of 1920x1080 pixels unfilled: cells of 18"
              <> " would fit." ]
  , testCase "validateFullscreenFit: scale 1 at 1024x768 exceeds it" $
      fullscreenFit True 1 (1280, 384) (1024, 768)
        @?= [ "The fullscreen picture, drawn at 1280x384 pixels, exceeds"
              <> " the output of 1024x768 pixels." ]
  -- A bitmap-only fontset, 8x8xb's cells of 10, at 1920x1080: letterboxed
  -- at scale 2.4 it would fill the output, and at 2, as SDL's integer scale
  -- draws it, it does not and is exempt.
  , testCase "validateFullscreenFit: a bitmap-only fontset at 2.4 or 2 fits" $
      forM_ [2.4, 2] $ \scale ->
        fullscreenFit False scale (800 * scale, 240 * scale) (1920, 1080)
          @?= []
  , testCase "validateFullscreenFit: a scalable fontset at 2 does not fill it" $
      fullscreenFit True 2 (1600, 480) (1920, 1080)
        @?= [ "The fullscreen picture, drawn at 1600x480 pixels in cells of 20,"
              <> " leaves the output of 1920x1080 pixels unfilled: cells of 22"
              <> " would fit." ]
  -- SDL's float rounding is allowed one pixel, in width and in height,
  -- or one unit of the logical size, where that is larger.
  , testCase "validateFullscreenFit: a picture a pixel over the output fits" $
      forM_ [ (0.8, (1025, 307.2), (1024, 768))
            , (0.9375, (1200, 361), (1280, 360)) ] $ \(scale, drawn, output) ->
        fullscreenFit True scale drawn output @?= []
  , testCase "validateFullscreenFit: more than a pixel over exceeds it" $ do
      fullscreenFit True 0.8 (1025.5, 307.2) (1024, 768)
        @?= [ "The fullscreen picture, drawn at 1025.5x307.2 pixels, exceeds"
              <> " the output of 1024x768 pixels." ]
      fullscreenFit True 0.9375 (1200, 361.5) (1280, 360)
        @?= [ "The fullscreen picture, drawn at 1200x361.5 pixels, exceeds"
              <> " the output of 1280x360 pixels." ]
  , testCase "validateFullscreenFit: SDL3's viewport, rounded up, fits" $ do
      -- What sdl2-compat reports for cells of 24 on a screen of 2256x1504,
      -- where the picture drawn is 2256 pixels wide.
      let scale = 1.17499995
      fullscreenFit True scale (1921 * scale, 577 * scale) (2256, 1504) @?= []
      fullscreenFit True scale (1922 * scale, 577 * scale) (2256, 1504)
        @?= [ "The fullscreen picture, drawn at 2258.3x678 pixels, exceeds"
              <> " the output of 2256x1504 pixels." ]
  ]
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
  fullscreenFit scalable scale =
    validateFullscreenFit (80, 24) scalable (scale, scale)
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
