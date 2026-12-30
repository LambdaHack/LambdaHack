-- | The chosen fontset's fonts, resolved from the client options in one place
-- for every frontend that draws with fonts: SDL loads them and the browser is
-- handed them. The UI asks, at every frame and without resolving them,
-- whether there are auxiliary fonts to lay its texts out in. The config
-- file's fonts are validated at its load, before any of that, and the picture
-- SDL draws with them in fullscreen is checked against its output at startup.
module Game.LambdaHack.Client.UI.Frontend.Fonts
  ( ChosenFont(..), cfIsBitmap, ChosenFonts(..), resolveFonts
  , hasAuxiliaryFonts, validateFonts, validateFullscreenFit, fontKind
  , resolveScalableMapFont, calculateFontScale
  ) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import qualified Data.Text as T
import           Numeric (showFFloat)

import Game.LambdaHack.Client.UI.UIOptions
import Game.LambdaHack.Common.ClientOptions
import Game.LambdaHack.Common.Misc

-- | A font as a frontend loads it: its definition in the config file, its
-- file, its size in pixels with @allFontsScale@ applied, 0 for
-- a bitmap font, whose size its file fixes, and its name in the config file.
data ChosenFont = ChosenFont
  { cfDefinition :: FontDefinition
  , cfFile       :: Text
  , cfSize       :: Int
  , cfName       :: Text
  }
  deriving (Show, Eq)

-- | Whether the font is a bitmap one, whose size its file fixes.
cfIsBitmap :: ChosenFont -> Bool
cfIsBitmap ChosenFont{cfDefinition} = case cfDefinition of
  FontMapBitmap{} -> True
  _ -> False

-- | The map font, whose size sizes the cell, and the three auxiliary
-- fonts, proportional regular, proportional bold and monospace, all three
-- or none.
data ChosenFonts = ChosenFonts
  { cfMap       :: ChosenFont
  , cfAuxiliary :: Maybe (ChosenFont, ChosenFont, ChosenFont)
  }
  deriving (Show, Eq)

-- | Resolve the chosen fontset, or say why it cannot be. At scale 1 the
-- map font is the bitmap one where the fontset names one, else the
-- scalable one; at any other scale it is the scalable one.
--
-- A fontset the config file does not define, which only the launch option
-- @--fontset@ can name, and a scale the chosen fontset cannot be drawn at are
-- the player's, and are refused in one plain line. No other refusal can be
-- reached: @applyUIOptions@ always chooses a fontset and a scale, and
-- 'validateFonts' reports the config file's bugs at its load.
resolveFonts :: ClientOptions -> Either String ChosenFonts
resolveFonts ClientOptions{ schosenFontset
                          , sfontsets
                          , sfonts
                          , sallFontsScale } = do
  fontsetID <- maybe (Left "No fontset chosen") Right schosenFontset
  fontset <- maybe (Left $ T.unpack $ "No fontset" <+> quote fontsetID
                                      <+> "is defined in the config file.")
                   Right
                   (lookup fontsetID sfontsets)
  scale <- maybe (Left "No allFontsScale set") Right sallFontsScale
  let lookupFont t
        | T.null t = Right Nothing
        | otherwise = case lookup t sfonts of
            Nothing -> Left $ "Font not defined in config file"
                              `showFailure` t
            Just def -> Right $ Just $ chosen t def
      chosen t def =
        let (file, size) = case def of
              FontProportional fname fsize _ -> (fname, fsize)
              FontMonospace fname fsize _ -> (fname, fsize)
              FontMapScalable fname fsize _ _ -> (fname, fsize)
              FontMapBitmap fname _ -> (fname, 0)
        in ChosenFont def file (round $ scale * intToDouble size) t
      scalable = lookupFont (fontMapScalable fontset)
      noMapFont = "Neither bitmap nor scalable map font defined"
                  `showFailure` fontsetID
  cfMap <-
    if scale == 1.0
    then lookupFont (fontMapBitmap fontset) >>= \case
      Just font -> Right font
      Nothing -> scalable >>= maybe (Left noMapFont) Right
    else scalable >>= maybe
      (Left $ if T.null $ fontMapBitmap fontset
              then noMapFont
              else T.unpack $ "Fontset" <+> quote fontsetID
                   <+> "has only a bitmap map font, which allFontsScale"
                   <+> showScale scale <+> "cannot scale.")
      Right
  auxiliary <- (,,) <$> lookupFont (fontPropRegular fontset)
                    <*> lookupFont (fontPropBold fontset)
                    <*> lookupFont (fontMono fontset)
  cfAuxiliary <- case auxiliary of
    (Just prop, Just bold, Just mono) -> Right $ Just (prop, bold, mono)
    (Nothing, Nothing, Nothing) -> Right Nothing
    _ -> Left $ "Either all auxiliary fonts should be defined or none"
                `showFailure` fontset
  let scaled = cfMap : maybe [] (\(prop, bold, mono) -> [prop, bold, mono])
                                cfAuxiliary
  case find (\font -> not (cfIsBitmap font) && cfSize font < 1) scaled of
    Just ChosenFont{cfName} ->
      Left $ T.unpack $ "Font" <+> quote cfName <+> "at allFontsScale"
                        <+> showScale scale <+> "is smaller than one pixel."
    Nothing -> return ChosenFonts{..}

-- | The offences in the config file's fonts, listed as content validation
-- lists its own: what is wrong with the file alone, whatever launch options
-- override, in every fontset and font, not only the chosen ones. The shipped
-- config has none, which every startup asserts, so any other is the player's
-- file's.
validateFonts :: UIOptions -> [Text]
validateFonts UIOptions{uFonts, uFontsets, uChosenFontset, uAllFontsScale} =
  concatMap validateFontset uFontsets
  ++ [ "allFontsScale is" <+> showScale uAllFontsScale
       <> ", but it must be a positive finite number."
     | not $ uAllFontsScale > 0 && not (isInfinite uAllFontsScale) ]
  ++ [ "chosenFontset is" <+> quote uChosenFontset
       <> ", which is not a fontset in [fontsets]."
     | isNothing $ lookup uChosenFontset uFontsets ]
  ++ [ "Font" <+> quote font <+> "has size" <+> tshow size
       <> ", but a font's size must be positive."
     | (font, def) <- uFonts
     , size <- case def of
         FontProportional _ fsize _ -> [fsize]
         FontMonospace _ fsize _ -> [fsize]
         FontMapScalable _ fsize _ _ -> [fsize]
         FontMapBitmap{} -> []
     , size <= 0 ]
 where
  validateFontset (fontsetID, FontSet{..}) =
    let fontset = "Fontset" <+> quote fontsetID
        -- Each slot with the kinds of font it may hold: a proportional slot
        -- may hold a monospace font too, as the shipped monospace fontsets'
        -- do.
        slots = [ ("fontMapScalable", fontMapScalable, isMapScalable)
                , ("fontMapBitmap", fontMapBitmap, isMapBitmap)
                , ("fontPropRegular", fontPropRegular, isProportional)
                , ("fontPropBold", fontPropBold, isProportional)
                , ("fontMono", fontMono, isMonospace) ]
        named = filter (\(_, font, _) -> not $ T.null font) slots
        auxiliary = [fontPropRegular, fontPropBold, fontMono]
    in [ fontset <+> "names font" <+> quote font
         <> ", which is not defined in [fonts]."
       | (_, font, _) <- named, isNothing $ lookup font uFonts ]
       ++ [ fontset <+> "names some auxiliary fonts but not all three of"
            <+> "fontPropRegular, fontPropBold and fontMono."
          | any T.null auxiliary && not (all T.null auxiliary) ]
       ++ [ fontset <+> "names no map font: it needs fontMapScalable or"
            <+> "fontMapBitmap."
          | T.null fontMapScalable && T.null fontMapBitmap ]
       ++ [ fontset <+> "names" <+> quote font <+> "as its" <+> slot
            <> ", but" <+> quote font <+> "is a" <+> fontKind def <> "."
          | (slot, font, fits) <- named
          , Just def <- [lookup font uFonts]
          , not $ fits def ]
  isMapScalable = \case
    FontMapScalable{} -> True
    _ -> False
  isMapBitmap = \case
    FontMapBitmap{} -> True
    _ -> False
  isMonospace = \case
    FontMonospace{} -> True
    _ -> False
  isProportional = \case
    FontProportional{} -> True
    FontMonospace{} -> True
    _ -> False

-- | The offences in the picture SDL draws in fullscreen, given the grid's
-- width and height in cells, whether the chosen fontset names a scalable map
-- font, the width and height the grid is drawn at in output pixels and
-- the output's. Fullscreen is to show the whole grid as large as the output
-- allows.
--
-- The picture must not exceed the output in either dimension, or the grid is
-- cropped, but for the rounding described below. Where the fontset names a
-- scalable map font, the picture must also fill the output in its binding
-- dimension: a cell two pixels larger, the next size after a native cell's,
-- cells being even, must not fit in both dimensions, or the scalable font
-- loaded for that cell would show the grid larger and unresampled. A fontset
-- whose only map font is a bitmap one is exempt from the second half: a bitmap
-- stays sharp only when scaled by a whole number, which may leave a border.
--
-- Both hold where SDL letterboxes the logical size into the output, as it does
-- with its integer scale off: it fills the binding dimension and rounds the
-- viewport down or, in SDL3, up. So the picture may exceed the output by one
-- unit of the logical size, the renderer's scale in pixels, or by one pixel.
validateFullscreenFit :: (Int, Int) -> Bool -> (Double, Double)
                      -> (Double, Double) -> (Int, Int)
                      -> [Text]
validateFullscreenFit (cols, rows) scalableMapFont (scaleX, scaleY)
                      (drawnW, drawnH) (outputW, outputH) =
  let picture = "The fullscreen picture, drawn at" <+> showPixels drawnW
                <> "x" <> showPixels drawnH <+> "pixels"
      output = "the output of" <+> tshow outputW <> "x" <> tshow outputH
               <+> "pixels"
      cell = min (drawnW / intToDouble cols) (drawnH / intToDouble rows)
      fits c = c * intToDouble cols <= intToDouble outputW
               && c * intToDouble rows <= intToDouble outputH
  in [ picture <> ", exceeds" <+> output <> "."
     | drawnW > intToDouble outputW + max 1 scaleX
       || drawnH > intToDouble outputH + max 1 scaleY ]
     ++ [ picture <+> "in cells of" <+> showPixels cell <> ", leaves"
          <+> output <+> "unfilled: cells of" <+> showPixels (cell + 2)
          <+> "would fit."
        | scalableMapFont && fits (cell + 2) ]

-- | A font's kind as the config file names it.
fontKind :: FontDefinition -> Text
fontKind = \case
  FontProportional{} -> "FontProportional"
  FontMonospace{} -> "FontMonospace"
  FontMapScalable{} -> "FontMapScalable"
  FontMapBitmap{} -> "FontMapBitmap"

-- | A name as the player's messages quote it.
quote :: Text -> Text
quote t = "\"" <> t <> "\""

-- | A scale as the player would write it: @0.01@, not @1.0e-2@, and @1@,
-- not @1.0@.
showScale :: Double -> Text
showScale d = let s = T.pack $ showFFloat Nothing d ""
              in fromMaybe s $ T.stripSuffix ".0" s

-- | A length in pixels to a tenth, @1023.2@, and @16@, not @16.0@.
showPixels :: Double -> Text
showPixels d = let s = T.pack $ showFFloat (Just 1) d ""
               in fromMaybe s $ T.stripSuffix ".0" s

-- | Resolve the chosen fontset's scalable map font, independently of
-- allFontsScale and any bitmap map font it may also define. No refusal
-- can be reached: SDL resolves the fontset by 'resolveFonts' first,
-- and 'validateFonts' reports the config file's bugs at its load.
resolveScalableMapFont
  :: ClientOptions -> Either String (Maybe ChosenFont)
resolveScalableMapFont ClientOptions{schosenFontset, sfontsets, sfonts} = do
  fontsetID <- maybe (Left "No fontset chosen") Right schosenFontset
  fontset <- maybe (Left $ "Fontset not defined in config file"
                           `showFailure` fontsetID)
                   Right
                   (lookup fontsetID sfontsets)
  let fontName = fontMapScalable fontset
  if T.null fontName
  then return Nothing
  else do
    definition <- maybe
      (Left $ "Font not defined in config file" `showFailure` fontName)
      Right
      (lookup fontName sfonts)
    case definition of
      FontMapScalable fname size _ _ ->
        return $ Just $ ChosenFont definition fname size fontName
      _ ->
        Left $ "Selected scalable map font is not scalable"
               `showFailure` fontName

-- | Calculate the largest uniform font scale that allows the entire
-- game grid to fit within the available screen resolution.
-- The returned scale is rounded down to an even cell size.
-- All dimensions must be positive.
calculateFontScale :: (Int, Int) -> (Int, Int) -> (Int, Int) -> Double
calculateFontScale (nRows, nCols) (fontCellHeight, fontCellWidth)
                   (screenHeight, screenWidth) =
  min (fitScale scaleByWidth fontCellWidth)
      (fitScale scaleByHeight fontCellHeight)
 where
  scaleByWidth =
    intToDouble screenWidth
      / (intToDouble nCols * intToDouble fontCellWidth)
  scaleByHeight =
    intToDouble screenHeight
      / (intToDouble nRows * intToDouble fontCellHeight)
  fitScale scale cellSize =
    intToDouble (2 * floor (scale * intToDouble cellSize / 2))
      / intToDouble cellSize

-- | Whether the chosen fontset names auxiliary fonts, read off the fontset
-- alone. The UI asks at every frame, and a frontend that draws with fonts
-- resolves them once, at its startup, dying where 'resolveFonts' refuses
-- them. Where 'resolveFonts' succeeds, this is @isJust . cfAuxiliary@,
-- the auxiliary fonts being all three or none.
hasAuxiliaryFonts :: ClientOptions -> Bool
hasAuxiliaryFonts ClientOptions{schosenFontset, sfontsets} =
  case schosenFontset >>= flip lookup sfontsets of
    Just fontset -> not $ T.null $ fontPropRegular fontset
    Nothing -> False
