module Day01 (part1, part2) where

import Data.List
import Data.Ord

parse :: String -> [Int]
parse input = map read $ lines input

countFreq :: [Int] -> [(Int, Int)]
countFreq input = [(x, 1 + length xs) | (x : xs) <- group $ sort input]

part1 :: String -> Int
part1 input = product $ map fst $ take 3 $ sortOn (Down . snd) $ countFreq $ parse input

part2 :: String -> Int
part2 input = 0
