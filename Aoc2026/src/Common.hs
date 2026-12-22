module Common
  ( readInput
  , count
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Paths_Aoc2026 (getDataFileName)

-- | Read an input file from Aoc2026/data/, regardless of working directory.
readInput :: FilePath -> IO Text
readInput name = TIO.readFile =<< getDataFileName name

-- | Count occurrences of each element.
count :: Ord a => [a] -> Map a Int
count = M.fromListWith (+) . map (, 1)
