module Day04 (part1, part2) where

import Data.List

chunksOf :: Int -> [Char] -> [[Char]]
chunksOf _ [] = []
chunksOf k xs =
  let (chunk, rest) = splitAt k xs
   in chunk : chunksOf k rest

validCol :: String -> Bool
validCol col = allSame $ filter (/= '?') col

allSame :: (Eq a) => [a] -> Bool
allSame [] = True
allSame (x : xs) = all (== x) xs

validPeriod :: Int -> [Char] -> Bool
validPeriod k barcode = all validCol (transpose $ chunksOf k barcode)

findSmallest :: String -> Int
findSmallest barcode =
  case find (\k -> validPeriod k barcode) [1 .. length barcode] of
    Just x -> x
    Nothing -> length barcode

part1 :: String -> Int
part1 input = sum $ map findSmallest (lines input)

part2 :: String -> Int
part2 input = findSmallest $ concat (lines input)
