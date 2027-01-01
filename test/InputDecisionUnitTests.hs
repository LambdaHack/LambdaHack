-- | Tests for the decisions of InputDecision, and for
-- the web key-translation table, which feeds the browser
-- frontend's decisions and which the DeadKey bug class lived in
-- (@docs/wasm-frontend-unified-plan.md@, 0.1), against SDL's table too,
-- which a browser build doesn't have.
module InputDecisionUnitTests (inputDecisionUnitTests) where

import Prelude ()

import Game.LambdaHack.Core.Prelude

import Test.Tasty
import Test.Tasty.HUnit

#ifndef USE_BROWSER
import qualified Data.Char as Char
import           SDL.Input.Keyboard.Codes

import Game.LambdaHack.Client.UI.Frontend.Sdl (keyTranslate)
#endif
import           Game.LambdaHack.Client.UI.Frontend
  (KeyDecision (..), decideKey, decideMouseButton, decideWheel)
import qualified Game.LambdaHack.Client.UI.Key as K

inputDecisionUnitTests :: TestTree
inputDecisionUnitTests = testGroup "inputDecisionUnitTests"
  [ testGroup "decideKey squashes Shift out of the modifier"
      [ testCase (show modifier) $
          kdModifier (decideKey modifier (K.Char 'a')) @?= squashed
      | (modifier, squashed) <-
          [ (K.NoModifier, K.NoModifier)
          , (K.Shift, K.NoModifier)
          , (K.Control, K.Control)
          , (K.ControlShift, K.Control)
          , (K.Alt, K.Alt)
          , (K.AltShift, K.Alt)
          ]
      ]
  , testGroup "decideKey leaves the browser a bare Control chord of"
      [ testCase [c] $ do
          kdPreventBrowser (decideKey K.Control (K.Char c)) @?= False
          kdPreventBrowser (decideKey K.NoModifier (K.Char c)) @?= True
          kdPreventBrowser (decideKey K.ControlShift (K.Char c)) @?= True
      | c <- "+-0"
      ]
  , testCase "decideKey keeps other Control chords from the browser" $ do
      kdPreventBrowser (decideKey K.Control (K.Char 'a')) @?= True
      kdPreventBrowser (decideKey K.Control (K.Char 't')) @?= True
      kdPreventBrowser (decideKey K.Control K.Tab) @?= True
  , testCase "decideKey keeps Tab from the browser" $
      kdPreventBrowser (decideKey K.NoModifier K.Tab) @?= True
  , testCase "decideKey leaves the browser Alt chords, not Alt-Shift ones" $ do
      kdPreventBrowser (decideKey K.Alt (K.Char 'a')) @?= False
      kdPreventBrowser (decideKey K.AltShift (K.Char 'a')) @?= True
  , testCase "decideKey leaves the browser a dead key, under any modifier" $
      forM_ [minBound .. maxBound] $ \modifier ->
        kdPreventBrowser (decideKey modifier K.DeadKey) @?= False
  , testCase "decideKey empties the key queue on Esc and no other key" $ do
      forM_ [minBound .. maxBound] $ \modifier ->
        kdResetChan (decideKey modifier K.Esc) @?= True
      kdResetChan (decideKey K.NoModifier K.Return) @?= False
      kdResetChan (decideKey K.Control (K.Char 'c')) @?= False
  , testCase "decideWheel turns a delta beyond 0.01 into the wheel's key" $
      forM_ [ (-100, Just K.WheelNorth), (-0.02, Just K.WheelNorth)
            , (-0.01, Nothing), (0, Nothing), (0.01, Nothing)
            , (0.02, Just K.WheelSouth), (100, Just K.WheelSouth) ] $
        \(deltaY, expected) ->
          assertEqual ("deltaY " ++ show deltaY) expected (decideWheel deltaY)
  , testCase "decideMouseButton reads DOM button codes, any other as left" $
      forM_ [ (0, K.LeftButtonRelease), (1, K.MiddleButtonRelease)
            , (2, K.RightButtonRelease), (3, K.LeftButtonRelease)
            , (4, K.LeftButtonRelease) ] $
        \(button, expected) ->
          assertEqual ("button " ++ show button)
                      expected (decideMouseButton button)
  , testGroup "keyTranslateWeb"
      [ testCase (show s ++ (if shift then " with Shift" else "")) $
          K.keyTranslateWeb s shift @?= expected
      | (s, shift, expected) <- keyTranslateWebTable
      ]
#ifndef USE_BROWSER
  , testCase "SDL's keys and the browser's agree on a US keyboard, bar some" $
      [ (webKey, shift, sdl, web)
      | (keycode, unshifted, shifted) <- usKeyboard
      , (webKey, shift) <- [(unshifted, False), (shifted, True)]
      , let sdl = keyTranslate shift keycode
            web = K.keyTranslateWeb webKey shift
      , not $ sameKey sdl web ] @?= knownDifferences
#endif
  ]

-- | @KeyboardEvent.key@ values, the flag 'K.keyTranslateWeb' takes for
-- Shift held, and the key each translates to.
keyTranslateWebTable :: [(String, Bool, K.Key)]
keyTranslateWebTable =
  [ ("Tab", False, K.Tab)
  , ("Tab", True, K.BackTab)
  , ("Escape", False, K.Esc)
  , ("Esc", False, K.Esc)
  , ("Enter", False, K.Return)
  , (" ", False, K.Space)
  , ("Backspace", False, K.BackSpace)
  , ("ArrowUp", False, K.Up)
  , ("ArrowUp", True, K.KP '8')
  , ("Home", False, K.Home)
  , ("Home", True, K.KP '7')
  , ("Clear", False, K.Begin)
  , ("Clear", True, K.KP '5')
  , ("1", False, K.Char '1')
  , ("1", True, K.KP '1')
  , ("F1", False, K.Fun 1)
  , ("F12", False, K.Fun 12)
  , ("/", False, K.Char '/')
  , ("/", True, K.Char '?')
  , ("+", False, K.Char '+')
  , ("Add", False, K.Char '+')
  , ("a", False, K.Char 'a')
  , ("A", True, K.Char 'A')
  , ("\x00A7", False, K.Char '`')
  , ("\x00A7", True, K.Char '\x00A7')
  , ("Unidentified", False, K.Begin)
  , ("NoSuchKey", False, K.Unknown "NoSuchKey")
  ]
  ++ [ (s, shift, K.DeadKey)
     | s <- [ "Dead", "Shift", "Control", "Meta", "Menu", "ContextMenu"
            , "Alt", "AltGraph", "Num_Lock", "NumLock", "Caps_Lock"
            , "CapsLock", "Win" ]
     , shift <- [False, True] ]

#ifndef USE_BROWSER
-- | Whether two keys are the same in the game, where any unknown key is as good
-- as another.
sameKey :: K.Key -> K.Key -> Bool
sameKey K.Unknown{} K.Unknown{} = True
sameKey key1 key2 = key1 == key2

-- | The keys of a US keyboard: SDL's keycode, the same with Shift and without,
-- and a browser's @KeyboardEvent.key@ without Shift and with it. The keys
-- of the numeric keypad that NumLock changes are listed with it off and then
-- with it on, which a keycode doesn't show.
usKeyboard :: [(Keycode, String, String)]
usKeyboard =
  [ (Keycode $ toEnum $ Char.ord c, [c], [Char.toUpper c]) | c <- ['a'..'z'] ]
  ++ [ (KeycodeBackquote, "`", "~")
     , (Keycode1, "1", "!")
     , (Keycode2, "2", "@")
     , (Keycode3, "3", "#")
     , (Keycode4, "4", "$")
     , (Keycode5, "5", "%")
     , (Keycode6, "6", "^")
     , (Keycode7, "7", "&")
     , (Keycode8, "8", "*")
     , (Keycode9, "9", "(")
     , (Keycode0, "0", ")")
     , (KeycodeMinus, "-", "_")
     , (KeycodeEquals, "=", "+")
     , (KeycodeLeftBracket, "[", "{")
     , (KeycodeRightBracket, "]", "}")
     , (KeycodeBackslash, "\\", "|")
     , (KeycodeSemicolon, ";", ":")
     , (KeycodeQuote, "'", "\"")
     , (KeycodeComma, ",", "<")
     , (KeycodePeriod, ".", ">")
     , (KeycodeSlash, "/", "?")
     ]
  ++ [ (keycode, webKey, webKey)
     | (keycode, webKey) <-
         [ (KeycodeSpace, " ")
         , (KeycodeEscape, "Escape")
         , (KeycodeReturn, "Enter")
         , (KeycodeBackspace, "Backspace")
         , (KeycodeTab, "Tab")
         , (KeycodeUp, "ArrowUp")
         , (KeycodeDown, "ArrowDown")
         , (KeycodeLeft, "ArrowLeft")
         , (KeycodeRight, "ArrowRight")
         , (KeycodeHome, "Home")
         , (KeycodeEnd, "End")
         , (KeycodePageUp, "PageUp")
         , (KeycodePageDown, "PageDown")
         , (KeycodeInsert, "Insert")
         , (KeycodeDelete, "Delete")
         , (KeycodePrintScreen, "PrintScreen")
         , (KeycodeScrollLock, "ScrollLock")
         , (KeycodePause, "Pause")
         , (KeycodeF1, "F1")
         , (KeycodeF2, "F2")
         , (KeycodeF3, "F3")
         , (KeycodeF4, "F4")
         , (KeycodeF5, "F5")
         , (KeycodeF6, "F6")
         , (KeycodeF7, "F7")
         , (KeycodeF8, "F8")
         , (KeycodeF9, "F9")
         , (KeycodeF10, "F10")
         , (KeycodeF11, "F11")
         , (KeycodeF12, "F12")
         , (KeycodeLShift, "Shift")
         , (KeycodeRShift, "Shift")
         , (KeycodeLCtrl, "Control")
         , (KeycodeRCtrl, "Control")
         , (KeycodeLAlt, "Alt")
         , (KeycodeRAlt, "Alt")
         , (KeycodeLGUI, "Meta")
         , (KeycodeRGUI, "Meta")
         , (KeycodeApplication, "ContextMenu")
         , (KeycodeCapsLock, "CapsLock")
         , (KeycodeNumLockClear, "NumLock")
         , (KeycodeKPDivide, "/")
         , (KeycodeKPMultiply, "*")
         , (KeycodeKPMinus, "-")
         , (KeycodeKPPlus, "+")
         , (KeycodeKPEnter, "Enter")
         ]
     ]
  ++ concat [ [(keycode, off, on), (keycode, on, off)]
            | (keycode, off, on) <-
                [ (KeycodeKP1, "End", "1")
                , (KeycodeKP2, "ArrowDown", "2")
                , (KeycodeKP3, "PageDown", "3")
                , (KeycodeKP4, "ArrowLeft", "4")
                , (KeycodeKP5, "Clear", "5")
                , (KeycodeKP6, "ArrowRight", "6")
                , (KeycodeKP7, "Home", "7")
                , (KeycodeKP8, "ArrowUp", "8")
                , (KeycodeKP9, "PageUp", "9")
                , (KeycodeKP0, "Insert", "0")
                , (KeycodeKPPeriod, "Delete", ".")
                ]
            ]

-- | Where the two tables differ on that keyboard: the browser's name of the key
-- and whether Shift is held, then the key in SDL and in the browser.
knownDifferences :: [(String, Bool, K.Key, K.Key)]
knownDifferences =
  -- With Shift these walk in SDL and run in the browser.
  [ ("ArrowUp", True, K.Up, K.KP '8')
  , ("ArrowDown", True, K.Down, K.KP '2')
  , ("ArrowLeft", True, K.Left, K.KP '4')
  , ("ArrowRight", True, K.Right, K.KP '6')
  , ("Home", True, K.Home, K.KP '7')
  , ("End", True, K.End, K.KP '1')
  , ("PageUp", True, K.PgUp, K.KP '9')
  , ("PageDown", True, K.PgDn, K.KP '3')
  ]
  -- No command is bound to this key.
  ++ [ ("PrintScreen", shift, K.PrintScreen, K.Unknown "PrintScreen")
     | shift <- [False, True] ]
  -- These are unknown commands in SDL and dead keys in the browser.
  ++ [ ("ContextMenu", shift, keyTranslate shift KeycodeApplication, K.DeadKey)
     | shift <- [False, True] ]
  ++ [ ("CapsLock", shift, keyTranslate shift KeycodeCapsLock, K.DeadKey)
     | shift <- [False, True] ]
  -- The keys of the keypad don't depend on NumLock in SDL.
  ++ [ ([c], False, key, K.Char c)
     | (c, key) <- [ ('1', K.End), ('2', K.Down), ('3', K.PgDn), ('4', K.Left)
                   , ('5', K.Begin), ('6', K.Right), ('7', K.Home)
                   , ('8', K.Up), ('9', K.PgUp) ] ]
  ++ [ ("0", True, K.KP '0', K.Char '0')
     , ("0", False, K.Insert, K.Char '0')
     , ("Insert", True, K.KP '0', K.Insert)
     , ("Delete", False, K.Char '.', K.Delete)
     , ("Delete", True, K.Char '.', K.Delete) ]
#endif
