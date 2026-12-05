module Day05 (part1, part2) where

import Data.Set (Set)
import Data.Set qualified as Set
import Numeric (showOct)

replaceDigit :: Char -> Char -> Int -> Int
replaceDigit old new n =
  read $ map (\c -> if c == old then new else c) (show n)

appendDigit :: Char -> Int -> Int
appendDigit c n = read $ show n ++ [c]

parseButton :: String -> (Int -> Int)
parseButton "oct" = \n -> read (showOct n "")
parseButton "bksp" = (`div` 10)
parseButton ('*' : xs) = (*) (read xs)
parseButton ('/' : xs) = (`div` read xs)
parseButton s =
  case break (== '-') s of
    (a, '-' : '>' : b) -> replaceDigit (head a) (head b)
    (x, _) -> appendDigit $ head x

step :: [Int -> Int] -> Set Int -> Set Int
step buttons cur =
  Set.union cur $
    Set.fromList [btn n | n <- Set.toList cur, btn <- buttons]

getSum :: ((Set Int -> Set Int) -> Set Int -> Set Int) -> String -> Int
getSum get input =
  let buttons = map (parseButton . filter (`notElem` "[]")) (words input)
      reachable = get (step buttons) (Set.singleton 0)
   in sum reachable

part1 :: String -> Int
part1 = getSum (\k a -> iterate k a !! 3)

fixpoint :: (Eq a) => (a -> a) -> a -> a
fixpoint f x
  | next == x = x
  | otherwise = fixpoint f next
  where
    next = f x

part2 :: String -> Int
part2 = getSum (\s -> fixpoint (Set.filter (<= 9999) . s))
