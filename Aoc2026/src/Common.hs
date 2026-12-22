module Common
  ( readInput
  , histogram
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Paths_Aoc2026 (getDataFileName)

-- | Read an input file from Aoc2026/data/, regardless of working directory.
readInput :: FilePath -> IO String
readInput name = readFile =<< getDataFileName name

-- | Count occurrences of each element.
histogram :: Ord a => [a] -> Map a Int
histogram = M.fromListWith (+) . map (, 1)
