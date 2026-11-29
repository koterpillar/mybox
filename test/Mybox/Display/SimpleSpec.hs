module Mybox.Display.SimpleSpec where

import Data.Version

import Mybox.Display
import Mybox.Display.SpecUtils
import Mybox.Prelude
import Mybox.SpecBase

run :: Eff '[AppDisplay] () -> String
run act = let ((), logs) = runPureEff $ runSimpleDisplayPure @MDisplay act in logs

spec :: Spec
spec = do
  describe "runSimpleDisplay" $ do
    it "displays warnings" $ do
      let logs = run $ do
            displayWarning "missing token"
            displayWarning "rate limit"
      logs `shouldBe` "Warning: missing token\nWarning: rate limit\n"
    it "displays version" $ do
      let logs = run $ displayVersion $ makeVersion [1, 2, 3]
      logs `shouldBe` "mybox 1.2.3\n"
    it "displays and updates the banner" $ do
      let logs = run $ do
            displayWarning "before"
            displayBannerWhile (bannerInstalling "one") $ displayWarning "inside"

            displayWarning "after"
            displayBanner $
              bannerChecking "two" <> bannerInstalling "three" <> bannerInstalling "four"

      logs
        `shouldBe` unlines
          [ "Warning: before"
          , "installing one"
          , "Warning: inside"
          , "Warning: after"
          , "installing four, three"
          , "checking two"
          ]
