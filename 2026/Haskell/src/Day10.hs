module Day10 where

import Lib
import Linear (V2(..))
import Advent.Coord
import Advent.Search
import Data.Maybe
import Control.Lens
import Control.Monad
import Control.Monad.State
import Data.List.Extra
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Text.RawString.QQ
import Text.ParserCombinators.Parsec hiding (count)

import Debug.Trace (trace)

data Harvest
  = Robot
  | Path
  | Crystal
  | Shelter
  deriving (Show, Eq, Ord)

toChar :: Harvest -> Char
toChar Path = '.'
toChar Robot = '@'
toChar Crystal = '#'
toChar Shelter = 'S'

toPath dir | dir == north = 'U'
toPath dir | dir == south = 'D'
toPath dir | dir == west = 'L'
toPath dir | dir == east = 'R'

-- part1 :: [Map Point Harvest] -> Int
-- part1 input = product $ map findDist input
--   where
--     findDist mp = sum $ map (sum . (`Map.restrictKeys` shelters) . dist) robots
--       where
--         dist start = dijkstra neighs [start]
--         robots = Map.keys $ Map.filter (== Robot) mp
--         shelters = Map.keysSet $ Map.filter (== Shelter) mp
--         neighs = map (1,) . filter ((`elem` [Just Path, Just Shelter]) . (`Map.lookup` mp)) . ordinalNeighbours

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
    -- findDist mp = sum $ map (sum . (`Map.restrictKeys` shelters) . dist) robots
    shelters = Map.keys $ Map.filter (== Shelter) input
    robots = Map.keys $ Map.filter (== Robot) input
    neighs = map (1,) . filter ((`elem` [Just Path, Just Robot]) . (`Map.lookup` input)) . ordinalNeighbours

-- part2 input = (maxX, maxY)
part2 input = reverse path -- searchOn fst step [robotStart]
 where
   Just (_, (_, path)) = find (\(_, (ps, path)) -> done ps) $ searchOn fst step [robotStart]
   robotStart = (,"") . Map.keysSet $ Map.filter (== Robot) input
   step (rs, path) = nub . filter (not . null) $ map (\dir -> setCost $ (,toPath dir : path) $ Set.map (\r -> rStep r dir) rs) [north, south, west, east]
   rStep r d = let r' = r + d in if checkValid r' then r' else r
   checkValid = ((`elem` [Just Robot, Just Path, Just Shelter]) . (`Map.lookup` input))
   done :: Foldable f => f Point -> Bool
   done = all ((== Shelter) . (input Map.!))
   setCost (ps, path) = (length path + maximum (map (ds Map.!) (Set.toList ps)), (ps, path))
   ds = distances input


-- Just for debugging the grid
dbg = displayGrid . Map.mapKeys (* V2 1 (-1)) . Map.map toChar

main :: IO ()
main = do

  let run str input = do
        putStrLn str
        -- mapM_ (putStrLn . dbg) input
        print $ part1 input
        let p2 = map part2 input
        -- mapM_ print $ head p2
        mapM_ print $ map length p2
        print $ product $ map length p2

-- 21 16 34
-- 31473598464
    
  run "\nTest:\n\n" $ parseInput testInput

  input <- parseInput <$> readFile "../data/day10.in"
  run "\nActual:\n\n" input

parseInput :: String -> [Map Point Harvest]
parseInput = map (parseAsciiMap f) . splitOn "\n\n"
  where
    f '.' = Just Path
    f '@' = Just Robot
    f '#' = Just Crystal
    f 'S' = Just Shelter
    f _ = Nothing

testInput = [r|###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################
|]

