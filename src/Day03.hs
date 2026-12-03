module Day03 (part1, part2) where

import Data.Set (Set)
import Data.Set qualified as Set

type Pos = (Int, Int)

parseTrees :: String -> Set Pos
parseTrees input =
  Set.fromList [(r, c) | (r, row) <- zip [0 ..] (lines input), (c, ch) <- zip [0 ..] row, ch == '#']

part1 :: String -> Int
part1 input =
  let trees = parseTrees input
      maxSide = max (length $ lines input) (length $ take 1 $ lines input)
   in length [(r, c) | (r, c) <- Set.toList trees, d <- [1 .. maxSide], Set.member (r, c + d) trees, Set.member (r + d, c) trees, Set.member (r + d, c + d) trees]

part2 :: String -> Int
part2 input = 0
