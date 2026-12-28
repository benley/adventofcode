module D4 (runD4) where

import Common (readInput)
import Control.Monad (replicateM)
import Data.List (find)
import Data.Maybe (fromJust)

colors :: [Char]
colors = "roygbv"

allPatternsOfLength :: Int -> [[Char]]
allPatternsOfLength n = replicateM n colors

allPatternsUpTo :: Int -> [[Char]]
allPatternsUpTo n = concatMap allPatternsOfLength [1..n]

findPatternFor :: [Char] -> [Char]
findPatternFor barcode =
  fromJust $ find (validate barcode) (allPatternsUpTo (length barcode))

runD4 :: IO ()
runD4 = do
  barcodes <- lines <$> readInput "day04-input.txt"
  print $ sum $ map (length . findPatternFor) barcodes

validate :: [Char] -> [Char] -> Bool
validate barcode pat = all (\(a,b) -> a==b || b=='?') (zip (cycle pat) barcode)
