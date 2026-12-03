module Main (main) where

import Day01 qualified (part1)

main :: IO ()
main = do
  input <- readFile "inputs/day01.txt"
  print (Day01.part1 input)
