module Main where

import D1 (runD1)
import D2 (runD2)
import D3 (runD3)
import D4 (runD4)
import D5 (runD5)
import D6 (runD6)
import D7 (runD7)
import D8 (runD8)
import D9 (runD9)
import D10 (runD10)
import D11 (runD11)
import D12 (runD12)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["d1"] -> runD1
    ["d2"] -> runD2
    ["d3"] -> runD3
    ["d4"] -> runD4
    ["d5"] -> runD5
    ["d6"] -> runD6
    ["d7"] -> runD7
    ["d8"] -> runD8
    ["d9"] -> runD9
    ["d10"] -> runD10
    ["d11"] -> runD11
    ["d12"] -> runD12
    _ -> putStrLn "Usage: cabal run Aoc2026:app -- d1..d12"
