module Day06 where

import Lib (mannDist)
import Linear (V2(..))
import Advent.Coord (origin, Coord, turnRight, left, up, down, right)
import Data.Maybe (listToMaybe, mapMaybe)
import Control.Monad (guard)
import Data.List.Extra (splitOn, find, permutations)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

keepInside :: Map Int [Int] -> Map Int [Int]
keepInside mp = 
  let toRemove = Map.keys $ Map.filter ((/= 4) . length) mp
   in Map.map (filter (`notElem` toRemove)) $ Map.filter ((== 4) . length) mp

assignCoord :: Map Int [Int] -> Maybe (Map Int Coord)
assignCoord mp = listToMaybe $ cs (Set.singleton origin) (Map.singleton corner origin) [(corner, origin)] -- [(1, V2 47 30)]
  where
    corner = fst . head . Map.toList $ Map.filter ((== 2) . length) mp
    cs seen coords [] = pure coords
    cs seen coords ((i, pos):rest) = do
      let neighs = mp Map.! i
      guard $ all ((== 1) . mannDist pos) $ mapMaybe (`Map.lookup` coords) neighs
      let ts = filter (`Map.notMember` coords) neighs
      new <- do
        dir <- permutations [up, right, down ,left]
        pure $ zipWith (\t d -> (t, pos + d)) ts dir
      guard $ all (`Set.notMember` seen) (map snd new)
      let coords' = coords <> Map.fromList new
          seen' = seen <> Set.fromList (map snd new)
      cs seen' coords' (rest <> new)

part2 :: Map Int [Int] -> String
part2 input = let V2 a b = solution in show a <> "," <> show b
  where
    solution = let Just c = find correct $ rotate grid in c Map.! 2026
    grid = let Just g = assignCoord input in g
    rotate g = do
      rot <- [id, Map.map turnRight, Map.map (turnRight . turnRight), Map.map (turnRight . turnRight . turnRight)] 
      mut <- [id, Map.map (* V2 (-1) 1)]
      pure . normalise . rot . mut $ g
    normalise :: Map Int Coord -> Map Int Coord
    normalise grid =
      let one = grid Map.! 1
          diff = (V2 47 30) - one
       in Map.map (+ diff) grid
    correct mp = all (\(i, p) -> mp Map.! i == p) [(1, V2 47 30), (2, V2 29 59), (3, V2 56 35)]

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day06.in"
  print . fst . Map.findMin . head . dropWhile ((> 1) . length) $ iterate keepInside input
  putStrLn $ part2 input

-- 256
-- 36,57

parseInput :: String -> Map Int [Int]
parseInput = Map.fromListWith (<>) . concat . concatMap f . lines
  where
    f str = let (i:rest) = splitOn "-" str
             in do
               let ii = read @Int i
               k <- map (read @Int) $ splitOn "," (head rest)
               pure [(ii, [k]), (k, [ii])]
