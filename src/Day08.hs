module Day08 (part1, part2) where

import Data.Foldable (toList)
import Data.Sequence (Seq, (><))
import Data.Sequence qualified as Seq

parseSituation :: String -> (String, Int, Int)
parseSituation input =
  case map words (lines input) of
    [ ["Seed:", seed],
      ["Password", "start:", start],
      ["Password", "length:", len]
      ] -> (seed, read start, read len)

getSlice :: Seq Char -> Int -> Int -> Seq Char
getSlice source start len =
  Seq.take len (Seq.drop start source)

transform :: Seq Char -> Int -> Int -> Seq Char
transform source start len =
  source >< Seq.reverse (getSlice source start len)

getFinal :: Seq Char -> (Int -> Bool) -> Int -> Seq Char
getFinal seed check n =
  if check (Seq.length seed)
    then getFinal (transform seed (n - 1) n) check (n + 1)
    else seed

part1 :: String -> String
part1 input =
  let (seed, start, len) = parseSituation input
      final = getFinal (Seq.fromList seed) (< (start + len - 1)) 1
   in toList (getSlice final (start - 1) len)

part2 :: String -> String
part2 input = ""
