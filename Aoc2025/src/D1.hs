-- |

module D1 where

parse :: String -> Int
parse ('L':n) = read n
parse ('R':n) = (-1) * read n

run :: Int -> [Int] -> [Int]
run pos (n:ns) = newpos : run newpos ns
  where newpos = (pos + n) `mod` 100

run _ [] = []

runD1 :: IO ()
runD1 = do
  input <- map parse . lines <$> readFile "data/day01-input.txt"
  let positions = run 50 input
  print (length $ filter (==0) positions)
