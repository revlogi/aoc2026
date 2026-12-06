module Day06 (part1, part2) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

type Graph = Map Int (Set Int)

parseLine :: String -> [(Int, Set Int)]
parseLine line =
  case map read $ words $ map (\c -> if c == '-' || c == ',' then ' ' else c) line of
    (u : vs) -> concat [[(u, Set.singleton v), (v, Set.singleton u)] | v <- vs]
    [] -> []

parseGraph :: String -> Graph
parseGraph input = Map.fromListWith Set.union $ concatMap parseLine (lines input)

bfs :: Set Int -> Set Int -> Graph -> Int
bfs visited frontier g =
  if Set.null nextFrontier then Set.findMin frontier else bfs (Set.union visited nextFrontier) nextFrontier g
  where
    candidates = Set.unions [g Map.! u | u <- Set.toList frontier]
    nextFrontier = Set.difference candidates visited

part1 :: String -> Int
part1 input = bfs border border graph
  where
    graph = parseGraph input
    border = Map.keysSet $ Map.filter (\ns -> Set.size ns < 4) graph

bfsDist :: Int -> Graph -> Map Int Int
bfsDist start g = go 0 (Map.singleton start 0) (Set.singleton start)
  where
    go d dists frontier
      | Set.null nextFrontier = dists
      | otherwise = go (d + 1) nextDists nextFrontier
      where
        candidates = Set.unions [g Map.! u | u <- Set.toList frontier]
        nextFrontier = Set.difference candidates (Map.keysSet dists)
        nextDists = Map.union dists (Map.fromSet (const (d + 1)) nextFrontier)

transforms :: [(Int, Int) -> (Int, Int)]
transforms =
  [ \(r, c) -> (r, c),
    \(r, c) -> (r, -c),
    \(r, c) -> (-r, c),
    \(r, c) -> (-r, -c),
    \(r, c) -> (c, r),
    \(r, c) -> (-c, r),
    \(r, c) -> (c, -r),
    \(r, c) -> (-c, -r)
  ]

getCoords :: Int -> Map Int Int -> Map Int Int -> Int -> (Int, Int)
getCoords s d0 d1 i =
  let di0 = d0 Map.! i
      di1 = d1 Map.! i
      r = (di0 + di1 - s) `div` 2
      c = (di0 - di1 + s) `div` 2
   in (r, c)

part2 :: String -> (Int, Int)
part2 input = transform (coords 2026)
  where
    graph = parseGraph input
    corners = Map.keysSet $ Map.filter (\ns -> Set.size ns == 2) graph
    c0 = Set.findMin corners
    otherCorners = Set.toList (Set.delete c0 corners)
    d0 = bfsDist c0 graph
    (s, c1) = minimum [(d0 Map.! u, u) | u <- otherCorners]
    d1 = bfsDist c1 graph
    coords = getCoords s d0 d1
    transform =
      head
        [ align
        | f <- transforms,
          let (fx1, fy1) = f (coords 1)
              dx = 47 - fx1
              dy = 30 - fy1
              align p = let (x, y) = f p in (x + dx, y + dy),
          align (coords 2) == (29, 59),
          align (coords 3) == (56, 35)
        ]
