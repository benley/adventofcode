{-# LANGUAGE MultilineStrings #-}
module D3
  ( runD3
  , checkAll
  , checkAllRotated
  , checkAllRotatedAt
  , checkSquareRotatedAt
  )
where

import Common ( readInput )
import Data.List ( (!?) )

getInput :: IO [String]
getInput = lines <$> readInput "day03-input.txt"

-- | Count how many squares exist in g (grid aligned)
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
  length $ filter (\n -> checkSquare (x, y) n g) sizes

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
  putStr "Part 2: "
  print $ checkAllRotated g

-- | Count how many squares in g, including rotation
checkAllRotated :: [String] -> Int
checkAllRotated g = do
  let height = length g
      width = maybe 0 length (g !? 0)
      coords = [(x, y) | x <- [0..(width - 1)], y <- [0..(height - 1)]]
  sum $ map (\(x, y) -> checkAllRotatedAt (x, y) g) coords

-- | Count squares from (x, y) with clockwise rotation 0 to <90 degrees
checkAllRotatedAt :: (Int, Int) -> [String] -> Int
checkAllRotatedAt (x1, y1) g = do
  let width = maybe 0 length (g !? 0)
      height = length g
      xRange = [x1+1 .. width-1]
      yRange = [y1   .. height-1]
      candidates = [(x2, y2) | x2 <- xRange, y2 <- yRange]
  length $ filter (\(x2, y2) -> checkSquareRotatedAt (x1, y1) (x2, y2) g) candidates

-- | Check if a square exists with given top-left and top-right corners,
-- | with the expectation that top-right is not above top-left
checkSquareRotatedAt :: (Int, Int) -> (Int, Int) -> [String] -> Bool
checkSquareRotatedAt (x1, y1) (x2, y2) g =
  let a = x2 - x1
      b = y2 - y1
  in all ((== Just '#') . at g)
    [ (x1,   y1),   (x1+a, y1+b)
    , (x1-b, y1+a), (x2-b, y2+a)
    ]
