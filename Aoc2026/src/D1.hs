module D1 where

import Common

import Data.List ( sortOn )
import Data.Map qualified as M
import Data.Ord ( Down(Down) )

getInput :: IO [Int]
getInput = map read . lines <$> readInput "day01-input.txt"

runD1 :: IO ()
runD1 = do
  d <- M.toList . histogram <$> getInput

  putStr "Part 1: "
  print $ (product . map fst . take 3 . sortOn (Down . snd)) d

  putStr "Part 2: "
  print $ (product . map fst . take 3 . sortOn snd) d
