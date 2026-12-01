module Day1Spec where

import Day1 ( _input, day1, day1b )
import Test.Hspec ( describe, it, shouldBe, Spec )

spec :: Spec
spec = do
  describe "Day1" $ do
    it "should do sample 1" $ do
      let expected = 186276
      day1 _input `shouldBe` expected
  describe "Day1b" $ do
    it "should do sample 1" $ do
      let expected = 193050
      day1b _input `shouldBe` expected
