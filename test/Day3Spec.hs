module Day3Spec where

import Day3
import Test.Hspec

spec :: Spec
spec = do
  describe "Day3" $ do
    it "should do sample 1" $ do
      let expected = 1
      day3 _input `shouldBe` expected
    it "should do sample 2" $ do
      let expected = 1
      day3 _input2 `shouldBe` expected
    it "should do sample 3" $ do
      let expected = 1
      day3 _input3 `shouldBe` expected
    it "should do sample 4" $ do
      let expected = 1
      day3 _input4 `shouldBe` expected
    it "should do sample 5" $ do
      let expected = 2
      day3 _input5 `shouldBe` expected
    it "should do sample 6" $ do
      let expected = 2
      day3 _input6 `shouldBe` expected
    it "should do sample 7" $ do
      let expected = 2
      day3 _input7 `shouldBe` expected
    it "should do sample 8" $ do
      let expected = 2
      day3 _input8 `shouldBe` expected
    it "should do sample 9" $ do
      let expected = 5
      day3 _input9 `shouldBe` expected
    it "should do sample 10" $ do
      let expected = 30
      day3 _input10 `shouldBe` expected

  describe "Day3b" $ do
    it "should do sample 1" $ do
      let expected = 1
      day3b _input `shouldBe` expected
    it "should do sample 2" $ do
      let expected = 1
      day3b _input11 `shouldBe` expected
