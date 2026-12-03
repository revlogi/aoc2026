module Day03 (part1, part2) where

import Data.Set (Set)
import Data.Set qualified as Set

type Pos = (Int, Int)

parseTrees :: [String] -> Set Pos
parseTrees board =
  Set.fromList [(r, c) | (r, row) <- zip [0 ..] board, (c, ch) <- zip [0 ..] row, ch == '#']

checkSquares :: Int -> Pos -> Int -> Set Pos -> Bool
checkSquares offset (r, c) d trees = Set.member (r + offset, c + d) trees && Set.member (r + d, c - offset) trees && Set.member (r + d + offset, c + d - offset) trees

countSquares :: (Int -> [Int]) -> String -> Int
countSquares offsets input =
  let board = lines input
      trees = parseTrees board
      rows = length board
      cols = case board of
        [] -> 0
        (firstRow : _) -> length firstRow
      maxSide = max cols rows
   in length [() | (r, c) <- Set.toList trees, d <- [1 .. maxSide], offset <- offsets maxSide, checkSquares offset (r, c) d trees]

part1 :: String -> Int
part1 = countSquares (\_ -> [0])

part2 :: String -> Int
part2 = countSquares (\m -> [0 .. m])
