module Main where

import Data.List (sortOn)
import Text.Printf (printf)

type Input = [Int]

countOccurences :: (Eq a) => [a] -> [(a, Int)]
countOccurences [] = []
countOccurences (x : xs) = (x, 1 + length (filter (== x) xs)) : countOccurences (filter (/= x) xs)

-- >>> countOccurences [1, 1, 1, 3, 3, 4]
-- [(1,3),(3,2),(4,1)]

sortedList :: (Ord a) => [(a, Int)] -> [a]
sortedList [] = []
sortedList xs = reverse $ map fst $ sortOn snd xs

-- >>> sortedList [(1,3),(3,2),(4,1)]
-- [1,3,4]

part1 :: Input -> Int
part1 input = foldr (*) 1 $ take 3 $ sortedList (countOccurences input)

part2 :: Input -> Int
part2 input = foldr (*) 1 $ take 3 $ reverse $ sortedList (countOccurences input)

main :: IO ()
main = do
  cont <- map read . lines <$> readFile "input.txt"
  printf "Part 1: %d\n" $ part1 cont
  printf "Part 2: %d\n" $ part2 cont
