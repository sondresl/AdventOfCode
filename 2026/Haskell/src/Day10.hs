module Day10 where

import Lib (parseAsciiMap, Point, ordinalNeighbours)
import Advent.Coord (east, west, south, north)
import Advent.Search (dijkstra, searchOn)
import Data.List.Extra (splitOn, find, nub)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

data Harvest
  = Robot
  | Path
  | Crystal
  | Shelter
  deriving (Show, Eq, Ord)

part1 :: [Map Point Harvest] -> Int
part1 = product . map summedDistances
  where
    summedDistances input = sum $ map (result Map.!) robots
      where
        robots = Map.keys $ Map.filter (== Robot) input
        result = distances input

distances :: Map Point Harvest -> Map Point Int
distances input = dijkstra neighs shelters
  where
    shelters = Map.keys $ Map.filter (== Shelter) input
    neighs = map (1,) . filter ((`elem` [Just Path, Just Robot]) . (`Map.lookup` input)) . ordinalNeighbours

part2 :: Map Point Harvest -> Int
part2 input = length path
  where
    Just (_, (_, path)) = find (done . fst . snd) $ searchOn fst step [robotStart]
    robotStart = (,"") . Map.keysSet $ Map.filter (== Robot) input
    step (rs, path) = nub . filter (not . null) $ map (\dir -> setCost $ (,toPath dir : path) $ Set.map (\r -> rStep r dir) rs) [north, south, west, east]
    rStep r d = let r' = r + d in if checkValid r' then r' else r
    checkValid = ((`elem` [Just Robot, Just Path, Just Shelter]) . (`Map.lookup` input))
    done = all ((== Shelter) . (input Map.!))
    setCost (ps, path) = (length path + maximum (map (ds Map.!) (Set.toList ps)), (ps, path))
    ds = distances input

    toPath :: Point -> Char
    toPath dir | dir == north = 'U'
    toPath dir | dir == south = 'D'
    toPath dir | dir == west  = 'L'
    toPath dir | dir == east  = 'R'

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day10.in"
  print $ part1 input
  print $ product $ map part2 input

-- 31473598464
-- 798033600

parseInput :: String -> [Map Point Harvest]
parseInput = map (parseAsciiMap f) . splitOn "\n\n"
  where
    f '.' = Just Path
    f '@' = Just Robot
    f '#' = Just Crystal
    f 'S' = Just Shelter
    f _ = Nothing

