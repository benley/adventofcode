{-# LANGUAGE MultilineStrings #-}

module D3Spec where

import D3 qualified
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "D3.checkAll" $ do
  it "one outer square" $
    D3.checkAll test1 `shouldBe` 1
  it "two nested squares" $
    D3.checkAll test2_nested `shouldBe` 2
  it "two offset squares" $
    D3.checkAll test2_offset `shouldBe` 2
  it "five squares" $
    D3.checkAll test5 `shouldBe` 5
  it "30 squares in a full 5x5 grid" $
    D3.checkAll test30 `shouldBe` 30

test1 :: [String]
test1 = lines
  """
  #...#
  .....
  .....
  .....
  #...#
  """

test2_nested :: [String]
test2_nested = lines
  """
  #..#
  .##.
  .##.
  #..#
  """

test2_offset :: [String]
test2_offset = lines
  """
  #...#..
  .......
  ..#...#
  .......
  #...#..
  .......
  ..#...#
  """

test5 :: [String]
test5 = lines
  """
  #.#.#
  .....
  #.#.#
  .....
  #.#.#
  """

test30 :: [String]
test30 = lines
  """
  #####
  #####
  #####
  #####
  #####
  """
