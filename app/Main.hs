module Main (main) where

import Control.Exception
import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified
import Day05 qualified
import Day06 qualified
import Day07 qualified
import Day08 qualified
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.IO (readFile')
import Text.Printf (printf)

timePart :: (Show a) => String -> (String -> a) -> String -> IO ()
timePart label solve input = do
  t0 <- getMonotonicTimeNSec
  let out = show (solve input)
  _ <- evaluate (length out)
  t1 <- getMonotonicTimeNSec
  let ms = fromIntegral (t1 - t0) / 1e6 :: Double
  printf "%s: %s (%.2f ms)\n" label out ms

runDay :: (Show a, Show b) => FilePath -> (String -> a) -> (String -> b) -> IO ()
runDay path p1 p2 = do
  input <- readFile' path
  timePart "Part 1" p1 input
  timePart "Part 2" p2 input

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
    "6" -> runDay ("inputs/day06" ++ suffix ++ ".txt") Day06.part1 Day06.part2
    "7" -> runDay ("inputs/day07" ++ suffix ++ ".txt") Day07.part1 Day07.part2
    "8" -> runDay ("inputs/day08" ++ suffix ++ ".txt") Day08.part1 Day08.part2
    _ -> putStrLn "Usage: cabal run aoc2026 -- <day> [example]"
