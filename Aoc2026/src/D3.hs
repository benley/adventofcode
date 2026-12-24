{-# LANGUAGE MultilineStrings #-}
module D3 (runD3, runTests) where

import Common ( readInput )
import Data.List ( (!?) )

getInput :: IO [String]
getInput = lines <$> readInput "day03-input.txt"

-- | Count how many squares exist in g
checkAll :: [String] -> Int
checkAll g = do
  let height = length g
      width = maybe 0 length (g !? 0)
      coords = [(x, y) | x <- [0..(width - 1)], y <- [0..(height - 1)]]
  sum $ map (\(x, y) -> checkAllAt (x, y) g) coords

-- | Count how many squares exist in g with top-left corner at (x, y)
checkAllAt :: (Int, Int) -> [String] -> Int
checkAllAt (x, y) g = do
  let width = maybe 0 length (g !? 0)
      sizes = [1 .. (width - 1)]
  length $ filter id [checkSquare (x, y) n g | n <- sizes]

-- | Check if a square of size n exists, starting from coordinate (x, y)
-- | and looking right + down
checkSquare :: (Int, Int) -> Int -> [String] -> Bool
checkSquare (x, y) n g =
  all ((== Just '#') . at g)
    [ (x, y),     (x + n, y)
    , (x, y + n), (x + n, y + n)
    ]

-- | Lookup a (x, y) coordinate in a 2d grid
at :: [String] -> (Int, Int) -> Maybe Char
at g (x, y) = g !? y >>= (!? x)

runD3 :: IO ()
runD3 = do
  g <- getInput
  putStr "Part 1: "
  print $ checkAll g

tests :: [(Int, [String])]
tests =
  [ (1, test1)
  , (2, test2)
  , (2, test2_2)
  , (5, test5)
  , (30, test30)
  ]


runTests :: IO ()
runTests = mapM_ check tests
  where check (expected, g) = do
          let actual = checkAll g
          if actual == expected
            then putStrLn ("PASS (" ++ show expected ++ ")")
            else putStrLn ("FAIL: expected " ++ show expected ++ ", got " ++ show actual)

test1 :: [String]
test1 = lines
  """
  #...#
  .....
  .....
  .....
  #...#
  """

test2 :: [String]
test2 = lines
  """
  #..#
  .##.
  .##.
  #..#
  """

test2_2 :: [String]
test2_2 = lines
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
