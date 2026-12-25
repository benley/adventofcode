{-# LANGUAGE MultilineStrings #-}

module D3Spec where

import D3 qualified
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "D3.checkAll" $ do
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

  describe "D3.checkSquareRotatedAt" $ do
    it "grid aligned" $
      D3.checkSquareRotatedAt (0, 0) (4, 0) test1
    it "rotated" $
      D3.checkSquareRotatedAt (1, 0) (4, 1) test1_rotated
    it "rotated, don't look up/left" $
      D3.checkSquareRotatedAt (4, 1) (1, 0) test1_rotated `shouldBe` False

  describe "D3.checkAllRotatedAt" $ do
    it "one outer square, grid aligned" $
      D3.checkAllRotatedAt (0, 0) test1 `shouldBe` 1
    it "one outer square, rotated" $
      D3.checkAllRotatedAt (1, 0) test1_rotated `shouldBe` 1
    it "2 squares, aligned" $
      D3.checkAllRotatedAt (0, 0) test6_aligned `shouldBe` 2
    it "2 squares, rotated" $
      D3.checkAllRotatedAt (2, 0) test6_rotated `shouldBe` 2

  describe "D3.checkAllRotated" $ do
    it "6 squares, aligned" $
      D3.checkAllRotated test6_aligned `shouldBe` 6
    it "6 squares, rotated" $
      D3.checkAllRotated test6_rotated `shouldBe` 6
    it "196 squares, full grid" $
      D3.checkAllRotated test196_rotated `shouldBe` 196

test1 :: [String]
test1 = lines
  """
  #...#
  .....
  .....
  .....
  #...#
  """

test1_rotated :: [String]
test1_rotated = lines
  """
  .#...
  ....#
  .....
  #....
  ...#.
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

test6_aligned :: [String]
test6_aligned = lines
  """
  #..#..#
  .......
  .......
  #..#..#
  .......
  .......
  #..#..#
  """

test6_rotated :: [String]
test6_rotated = lines
  """
  ..#....
  ....#..
  .#....#
  ...#...
  #....#.
  ..#....
  ....#..
  """

test196_rotated :: [String]
test196_rotated = lines
  """
  #######
  #######
  #######
  #######
  #######
  #######
  #######
  """
