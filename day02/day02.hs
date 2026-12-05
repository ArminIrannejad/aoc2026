module Main where

import Text.Printf (printf)

rule :: String
rule = "roygbv"

colorIndex :: Char -> Int
colorIndex color =
  case lookup color (zip rule [0 ..]) of
    Just index -> index
    Nothing -> error ("Invalid waypoint color: " ++ show color)

stepDistance :: Int -> Int -> Int
stepDistance from to = (to - from - 1) `mod` length rule + 1

parseInput :: String -> [Int]
parseInput cont = map colorIndex (filter (`notElem` " \t\r\n") cont)

part1 :: String -> Int
part1 cont = sum (zipWith stepDistance (colorIndex 'r' : targets) targets)
  where
    targets = parseInput cont

furthest :: Int -> Int -> [Int] -> Int
furthest from = foldr pick
  where
    pick color best
      | stepDistance from color > stepDistance from best = color
      | otherwise = best

-- >>> furthest 0 2 [4, 0, 3]
-- 0

removeOne :: Int -> [Int] -> [Int]
removeOne _ [] = []
removeOne x (y : ys)
  | x == y = ys
  | otherwise = y : removeOne x ys

-- >>> removeOne 3 [1, 3, 2, 3]
-- [1,2,3]

part2 :: String -> Int
part2 cont = go (colorIndex 'r') (parseInput cont)
  where
    go _ [] = 0
    go from remaining@(first : rest) =
      let next = furthest from first rest
       in stepDistance from next + go next (removeOne next remaining)

main :: IO ()
main = do
  cont <- readFile "input.txt"
  printf "Part 1: %d\n" $ part1 cont
  printf "Part 2: %d\n" $ part2 cont
