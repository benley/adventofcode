module D2 where

import Common (histogram, readInput, strip)
import Data.Map.Strict ( Map, (!?), adjust )

getInput :: IO [Char]
getInput = strip <$> readInput "day02-input.txt"

wpattern :: [Char]
wpattern = cycle "roygbv"

distance :: Char -> Char -> Int
distance a b = 1 + length (takeWhile (/= b) $ drop 1 $ dropWhile (/= a) wpattern)

part1 :: [Char] -> Int
part1 xs = sum $ zipWith distance ('r':xs) xs

-- | Get highest scoring potential next characters after c
bestDistances :: Char -> [Char]
bestDistances c = c : reverse (drop 1 (take 6 (dropWhile (/= c) wpattern)))

-- | Get the highest distance possible using the collection of chars from xs
part2 :: [Char] -> Int
part2 xs = part2' 'r' (histogram xs)

part2' :: Char -> Map Char Int -> Int
part2' x histo =
  case bestNext x histo of
    Just x' -> distance x x' + part2' x' (decrement x' histo)
    Nothing -> 0

-- | Return a copy of h with the value of x decremented by 1
decrement :: Char -> Map Char Int -> Map Char Int
decrement = adjust (subtract 1)

bestNext :: (Ord a, Num a) => Char -> Map Char a -> Maybe Char
bestNext x histo = do
  let next (c:cs) =
        case histo !? c of
          Nothing -> next cs
          Just n -> if n > 0 then Just c else next cs
      next [] = Nothing

  next (bestDistances x)

runD2 :: IO ()
runD2 = do
  ps <- getInput
  putStr "Part 1: "
  print $ part1 ps
  putStr "Part 2: "
  print $ part2 ps
