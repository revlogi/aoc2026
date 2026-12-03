module Main (main) where

import Day01 qualified
import Day02 qualified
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
    _ -> putStrLn "Usage: cabal run aoc2026 -- <day> [example]"
