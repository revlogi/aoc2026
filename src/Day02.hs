module Day02 (part1, part2) where

import Data.Maybe

data Color = R | O | Y | G | B | V deriving (Eq, Show, Enum)

stepDist :: (Color, Color) -> Int
stepDist (a, b) = if a == b then 6 else (fromEnum b - fromEnum a) `mod` 6

toColor :: Char -> Maybe Color
toColor 'r' = Just R
toColor 'o' = Just O
toColor 'y' = Just Y
toColor 'g' = Just G
toColor 'b' = Just B
toColor 'v' = Just V
toColor _ = Nothing

part1 :: String -> Int
part1 input =
  let colors = mapMaybe toColor input
   in sum $ map stepDist $ zip (R : colors) colors

part2 :: String -> Int
part2 input = 0
