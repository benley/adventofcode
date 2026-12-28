module D4 (runD4) where

import Common (readInput)
import Data.List (find, transpose)
import Data.List.Split (chunksOf)
import Data.Maybe (fromMaybe)
import Data.Set qualified as S

runD4 :: IO ()
runD4 = do
  barcodes <- lines <$> readInput "day04-input.txt"
  putStr $ "Part 1: " ++ show (sum (map findMin barcodes))
  putStr $ "Part 2: " ++ show (findMin (concat barcodes))

findMin :: String -> Int
findMin barcode = fromMaybe lb (find (`checkLength` barcode) [1..lb])
  where lb = length barcode

checkLength :: Int -> String -> Bool
checkLength n barcode = all check nthGroups
  where
    check xs = length (S.delete '?' (S.fromList xs)) <= 1
    nthGroups = transpose $ chunksOf n barcode
