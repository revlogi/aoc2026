module Day02 (part1, part2) where

import Data.List
import Data.Maybe
import Data.Ord

data Color = R | O | Y | G | B | V deriving (Eq, Show, Enum, Ord)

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

toColors :: String -> [Color]
toColors input = mapMaybe toColor input

walkDist :: [Color] -> Int
walkDist colors = sum $ map stepDist $ zip (R : colors) colors

part1 :: String -> Int
part1 input = walkDist $ toColors input

part2 :: String -> Int
part2 input =
  let (rs, rest) = partition (== R) $ toColors input
   in walkDist $ rs ++ sortOn Down rest
