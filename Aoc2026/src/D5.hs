module D5
  ( runD5
  , runButton
  , Button (..)
  )
where

import Control.Monad (replicateM)
import Data.Char (intToDigit)
import Data.Set qualified as S
import Numeric (showOct)

data Button
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | Oct
  | Bksp
  deriving Show

-- I don't feel like writing a parser for this
buttons :: [Button]
buttons =
  [ Replace 0 4
  , Divide 2
  , Oct
  , Append 8
  , Multiply 7
  , Replace 1 9
  , Multiply 6
  , Bksp
  , Append 9
  ]

runButton :: Int -> Button -> Int
runButton state (Append n)    = (state * 10) + n
runButton state (Multiply n)  = state * n
runButton state (Divide n)    = state `div` n
runButton state (Replace a b) = read [if c == intToDigit a then intToDigit b else c | c <- show state]
runButton state Oct           = read (showOct state "")
runButton state Bksp          = state `div` 10

runCombo :: [Button] -> Int
runCombo = foldl' runButton 0

allReachableBfs :: S.Set Int -> S.Set Int -> S.Set Int
allReachableBfs seen frontier =
  let next = S.fromList
        [ n'
        | n <- S.toList frontier
        , b <- buttons
        , let n' = runButton n b
        , n' <= 9999
        , n' `S.notMember` seen
        ]
  in if S.null next then seen else allReachableBfs (S.union seen next) next

runD5 :: IO ()
runD5 = do
  -- Part 1: sum of all values reachable in at most 3 button presses
  -- (actually exactly 3, but it works out the same for this set of buttons)
  let buttonCombos = replicateM 3 buttons
      nums = S.fromList (map runCombo buttonCombos)
  putStrLn $ "Part 1: " ++ show (sum nums)

  -- Part 2: sum of all values reachable in any number of button presses, up to 4 digits
  let allReachable = allReachableBfs (S.singleton 0) (S.singleton 0)
  putStrLn $ "Part 2: " ++ show (sum allReachable)
