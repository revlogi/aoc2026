module Day07 (part1, part2) where

import Data.List (sortOn)
import Data.Map.Lazy (Map)
import Data.Map.Lazy qualified as LMap
import Data.Map.Strict qualified as SMap
import Data.Maybe (mapMaybe)

data Description = Location (Int, Int) | Relative String (Int, Int) | Between String String

parseMap :: String -> Map String Description
parseMap input = LMap.fromList $ mapMaybe parseLine (lines input)

readInt :: String -> Int
readInt ('+' : s) = read s
readInt s = read s

parsePair :: String -> (Int, Int)
parsePair xy =
  case break (== ',') xy of
    (x, (',' : y)) -> (readInt x, readInt y)

parseLine :: String -> Maybe (String, Description)
parseLine line =
  case words line of
    [name, "is", "at", xy] -> Just (name, Location (parsePair xy))
    [name, "is", dxdy, "from", target] -> Just (name, Relative target (parsePair dxdy))
    [name, "is", "between", t1, "and", t2] -> Just (name, Between t1 t2)
    _ -> Nothing

resolveAll :: Map String Description -> Map String (Int, Int)
resolveAll m = resolved
  where
    resolved = LMap.map eval m
    eval (Location loc) = loc
    eval (Relative nc (dx, dy)) =
      let (x, y) = resolved LMap.! nc
       in (x + dx, y + dy)
    eval (Between a b) =
      let (x1, y1) = resolved LMap.! a
          (x2, y2) = resolved LMap.! b
       in ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

part1 :: String -> (Int, Int)
part1 input = (resolveAll $ parseMap input) LMap.! "SHOVEL"

type Rule = (String, Description)

type EqRow = (Map String Rational, Rational, Rational)

parseRules :: String -> [Rule]
parseRules input = mapMaybe parseLine (lines input)

ruleToRow :: Rule -> EqRow
ruleToRow (name, Location (x, y)) =
  (SMap.singleton name 1, fromIntegral x, fromIntegral y)
ruleToRow (name, Relative target (dx, dy)) =
  (SMap.fromListWith (+) [(name, 1), (target, -1)], fromIntegral dx, fromIntegral dy)
ruleToRow (name, Between t1 t2) =
  (SMap.fromListWith (+) [(name, 2), (t1, -1), (t2, -1)], 0, 0)

scaleRow :: Rational -> EqRow -> EqRow
scaleRow s (m, rx, ry) = (SMap.map (* s) m, rx * s, ry * s)

subRow :: Rational -> EqRow -> EqRow -> EqRow
subRow k (pm, prx, pry) (m, rx, ry) =
  ( SMap.filter (/= 0) $
      SMap.unionWith
        (+)
        m
        (SMap.map (* (-k)) pm),
    rx - k * prx,
    ry - k * pry
  )

elimVar :: String -> EqRow -> EqRow -> EqRow
elimVar v pivot row@(m, _, _) =
  case SMap.lookup v m of
    Just k -> subRow k pivot row
    Nothing -> row

eliminate :: String -> [EqRow] -> (Int, Int)
eliminate target (row@(m, rx, ry) : rest) =
  case SMap.lookupMin (SMap.delete target m) of
    Just (v, c) ->
      let pivot = scaleRow (1 / c) row
          rest' = map (elimVar v pivot) rest
       in eliminate target rest'
    Nothing ->
      case SMap.lookup target m of
        Just c -> (round (rx / c), round (ry / c))
        Nothing -> eliminate target rest

part2 :: String -> (Int, Int)
part2 input =
  let rows = sortOn (\(m, _, _) -> SMap.size m) $ map ruleToRow (parseRules input)
   in eliminate "X" rows
