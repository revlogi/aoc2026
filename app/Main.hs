module Main (main) where

import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified
import Day05 qualified
import System.Environment (getArgs)

runDay :: (Show a, Show b) => FilePath -> (String -> a) -> (String -> b) -> IO ()
runDay path p1 p2 = do
  input <- readFile path
  putStrLn $ "Part 1: " ++ show (p1 input)
  putStrLn $ "Part 2: " ++ show (p2 input)

main :: IO ()
main = do
  args <- getArgs
  let (day, suffix) = case args of
        [d] -> (d, "")
        [d, "example"] -> (d, "_example")
        _ -> ("", "")
  case day of
    "1" -> runDay ("inputs/day01" ++ suffix ++ ".txt") Day01.part1 Day01.part2
    "2" -> runDay ("inputs/day02" ++ suffix ++ ".txt") Day02.part1 Day02.part2
    "3" -> runDay ("inputs/day03" ++ suffix ++ ".txt") Day03.part1 Day03.part2
    "4" -> runDay ("inputs/day04" ++ suffix ++ ".txt") Day04.part1 Day04.part2
    "5" -> runDay ("inputs/day05" ++ suffix ++ ".txt") Day05.part1 Day05.part2
    _ -> putStrLn "Usage: cabal run aoc2026 -- <day> [example]"
