module Day01 (part1, part2) where

import Data.List
import Data.Ord

parse :: String -> [Int]
parse input = map read $ lines input

countFreq :: [Int] -> [(Int, Int)]
countFreq input = [(x, 1 + length xs) | (x : xs) <- group $ sort input]

countIDs :: (Ord a) => (Int -> a) -> String -> Int
countIDs order input = product $ map fst $ take 3 $ sortOn (order . snd) $ countFreq $ parse input

part1 :: String -> Int
part1 = countIDs Down

part2 :: String -> Int
part2 = countIDs id
