module D4 (runD4) where

import Common (readInput)
import Data.List (find)
import Data.Maybe (fromJust)
import Data.Set qualified as S

runD4 :: IO ()
runD4 = do
  barcodes <- lines <$> readInput "day04-input.txt"
  putStr "Part 1: "
  print $ sum (map findMin barcodes)

  putStr "Part 2: "
  print $ findMin (concat barcodes)

findMin :: String -> Int
findMin barcode = fromJust $ find (`checkLength` barcode) [1..(length barcode)]

everyNth :: Int -> [a] -> [a]
everyNth _ []     = []
everyNth n (x:xs) = x : everyNth n (drop (n - 1) xs)

checkLength :: Int -> String -> Bool
checkLength n barcode = all check nthGroups
  where
    check xs = length (S.delete '?' (S.fromList xs)) <= 1
    nthGroups = [everyNth n (drop k barcode) | k <- [0..(n-1)]]
