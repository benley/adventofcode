module D4 (runD4) where

import Common (readInput)
import Control.Monad (replicateM)
import Data.List (find)
import Data.Maybe (fromJust)

findPatternFor :: [Char] -> [Char]
findPatternFor barcode = fromJust $ find (validate barcode) patterns
  where patterns = concatMap (`replicateM` "roygbv") [1..]

validate :: [Char] -> [Char] -> Bool
validate barcode pat = all (\(a,b) -> a==b || b=='?') (zip (cycle pat) barcode)

runD4 :: IO ()
runD4 = do
  barcodes <- lines <$> readInput "day04-input.txt"
  putStr "Part 1: "
  print (sum $ map (length . findPatternFor) barcodes)
