module Day2Spec where

import Day2 ( _input, _input2, day2, day2b )
import Test.Hspec ( describe, it, pendingWith, shouldBe, Spec )

spec :: Spec
spec = do
  describe "Day2" $ do
    it "should do sample 1" $ do
      let expected = 16
      day2 _input `shouldBe` expected
    it "should do sample 2" $ do
      let expected = 11
      let input2 = "roygbv"
      day2 input2 `shouldBe` expected
    it "should do sample 3" $ do
      let expected = 30
      let input2 = "vbgyor"
      day2 input2 `shouldBe` expected
    it "should do sample 4" $ do
      let expected = 35
      let input2 = "vvvvvv"
      day2 input2 `shouldBe` expected
  describe "Day2b" $ do
    it "should do sample 1" $ do
      let expected = 32
      day2b _input2 `shouldBe` expected
    it "should do sample 2" $ do
      let input = "vrvbvg"
      let expected = 33
      day2b input `shouldBe` expected
    it "should do sample 3" $ do
      let input = "groovyyoyo"
      let expected = 55
      day2b input `shouldBe` expected
    it "should do sample 4" $ do
      let input = "roygbvroygbvroygbv"
      let expected = 103
      day2b input `shouldBe` expected
