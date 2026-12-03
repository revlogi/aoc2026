module Main (main) where

import Day01 qualified (part1, part2)

main :: IO ()
main = do
  -- input <- readFile "inputs/day01_example.txt"
  input <- readFile "inputs/day01.txt"
  print (Day01.part1 input)
  print (Day01.part2 input)
