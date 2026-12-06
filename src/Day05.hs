module Day05 (part1, part2) where

import Data.Set (Set)
import Data.Set qualified as Set

toOct :: Int -> Int
toOct 0 = 0
toOct n = toOct (n `quot` 8) * 10 + (n `rem` 8)

replaceDigit :: Int -> Int -> Int -> Int
replaceDigit old new n
  | n < 10 = if n == old then new else n
  | otherwise = replaceDigit old new (n `quot` 10) * 10 + (if d == old then new else d)
  where
    d = n `rem` 10

parseButton :: String -> (Int -> Int)
parseButton "oct" = toOct
parseButton "bksp" = (`quot` 10)
parseButton ('*' : xs) = let !k = read xs in (* k)
parseButton ('/' : xs) = let !k = read xs in (`quot` k)
parseButton s =
  case break (== '-') s of
    (a, '-' : '>' : b) ->
      let !old = read a
          !new = read b
       in replaceDigit old new
    (x, _) ->
      let !val = read x
          !mul = 10 ^ length x
       in \n -> n * mul + val

parseButtons :: String -> [Int -> Int]
parseButtons input = map (parseButton . filter (`notElem` "[]")) (words input)

bfs :: (Int -> Bool) -> [Int -> Int] -> [Set Int]
bfs valid buttons = go (Set.singleton 0) (Set.singleton 0)
  where
    go visited frontier
      | Set.null frontier = []
      | otherwise = frontier : go (Set.union visited nextFrontier) nextFrontier
      where
        candidates =
          Set.fromList
            [ next
            | n <- Set.toList frontier,
              btn <- buttons,
              let next = btn n,
              valid next
            ]
        nextFrontier = Set.difference candidates visited

part1 :: String -> Int
part1 input = sum $ map sum $ take 4 $ bfs (const True) buttons
  where
    buttons = parseButtons input

part2 :: String -> Int
part2 input = sum $ map sum $ bfs (<= 9999) buttons
  where
    buttons = parseButtons input
