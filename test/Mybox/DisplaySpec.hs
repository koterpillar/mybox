module Mybox.DisplaySpec where

import Mybox.Display
import Mybox.Display.ANSI
import Mybox.Display.SpecUtils
import Mybox.Display.Tmux
import Mybox.Spec.Utils
import Mybox.SpecBase

spec :: Spec
spec = sequential $ do
  describe "runDisplay" $
    it "selects simple display" $ do
      ((), output) <- writeHandle $ \h -> runDisplay h $ displayWarning "missing token"
      output `shouldBe` "Warning: missing token\n"

  describe "runDisplay in CI" $
    it "selects simple display" $ do
      ((), output) <-
        runTmuxWith $ \h ->
          withEnv "CI" (Just "true")
            $ withEnv "TERM" (Just "xterm-256color")
            $ runDisplay h
            $ displayBanner
            $ bannerModified "one"
      output `shouldBe` "installed one"

  describe "runDisplay without TERM" $
    it "selects simple display" $ do
      ((), output) <-
        runTmuxWith $ \h ->
          withEnv "CI" Nothing
            $ withEnv "TERM" Nothing
            $ runDisplay h
            $ displayBanner
            $ bannerModified "one"
      output `shouldBe` "installed one"

  describe "supportsANSI" $ do
    it "supports a real terminal" $ do
      (ansi, _) <-
        runTmuxWith $ \h ->
          withEnv "CI" Nothing
            $ withEnv "TERM" (Just "xterm-256color")
            $ supportsANSI h
      ansi `shouldBe` True

    it "does not support a terminal in CI" $ do
      (ansi, _) <-
        runTmuxWith $ \h ->
          withEnv "CI" (Just "true")
            $ withEnv "TERM" (Just "xterm-256color")
            $ supportsANSI h
      ansi `shouldBe` False

    it "does not support a terminal without TERM" $ do
      (ansi, _) <-
        runTmuxWith $ \h ->
          withEnv "CI" Nothing
            $ withEnv "TERM" Nothing
            $ supportsANSI h
      ansi `shouldBe` False
