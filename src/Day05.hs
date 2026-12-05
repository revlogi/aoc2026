module Day05 (part1, part2) where

import Data.Set (Set)
import Data.Set qualified as Set
import Numeric (showOct)

parseButton :: String -> (Int -> Int)
parseButton "oct" = \n -> read (showOct n "")
parseButton "bksp" = (`div` 10)
parseButton ('*' : xs) = (*) (read xs)
parseButton ('/' : xs) = (`div` read xs)
parseButton s =
  case break (== '-') s of
    (a, '-' : '>' : b) -> replaceDigit (head a) (head b)
    (x, _) -> appendDigit $ head x
  where
    replaceDigit :: Char -> Char -> Int -> Int
    replaceDigit old new n =
      read $ map (\c -> if c == old then new else c) (show n)

    appendDigit :: Char -> Int -> Int
    appendDigit c n = read $ show n ++ [c]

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
