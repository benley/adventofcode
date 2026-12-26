module D5Spec where

import D5 (Button(..), runButton)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "D5.runButton" $ do
    it "Append"    $ runButton 2   (Append 3)    `shouldBe` 23
    it "Multiply"  $ runButton 6   (Multiply 5)  `shouldBe` 30
    it "Divide"    $ runButton 118 (Divide 7)    `shouldBe` 16
    it "Replace"   $ runButton 101 (Replace 1 8) `shouldBe` 808
    it "Replace 0" $ runButton 0   (Replace 0 8) `shouldBe` 8
    it "Oct"       $ runButton 123  Oct          `shouldBe` 173
    it "Bksp"      $ runButton 321  Bksp         `shouldBe` 32
