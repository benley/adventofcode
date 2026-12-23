module D2 where

import Common (histogram, readInput, strip)
import Data.List ( find )
import Data.Map.Strict qualified as M

getInput :: IO [Char]
getInput = strip <$> readInput "day02-input.txt"

wpattern :: [Char]
wpattern = cycle "roygbv"

distance :: Char -> Char -> Int
distance a b = 1 + length (takeWhile (/= b) $ drop 1 $ dropWhile (/= a) wpattern)

part1 :: [Char] -> Int
part1 xs = sum $ zipWith distance ('r':xs) xs

-- | Get the highest distance possible using the collection of chars from xs
part2 :: [Char] -> Int
part2 xs = part1 (order 'r' (histogram xs))

-- | Generate the sequence for part 2
order :: Char -> M.Map Char Int -> [Char]
order x h =
  case bestNext x h of
    Just x' -> x' : order x' (decrement x' h)
    Nothing -> []

-- | Decrement a value by 1, dropping the key when it reaches 0
decrement :: Char -> M.Map Char Int -> M.Map Char Int
decrement = M.update (\n -> if n > 1 then Just (n - 1) else Nothing)

-- | Get highest scoring potential next characters after c
bestDistances :: Char -> [Char]
bestDistances c = reverse $ take 6 $ drop 1 $ dropWhile (/= c) wpattern

bestNext :: Char -> M.Map Char Int -> Maybe Char
bestNext x h = find (`M.member` h) (bestDistances x)

runD2 :: IO ()
runD2 = do
  ps <- getInput
  putStr "Part 1: "
  print $ part1 ps
  putStr "Part 2: "
  print $ part2 ps
