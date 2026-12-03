module Day03 where

import Lib (parseAsciiMap, tuple, combinations)
import Linear(V2(..))
import Advent.Coord (turnRight, Coord)
import Data.Maybe (mapMaybe)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

findSquare :: Set Coord -> (Coord, Coord) -> Maybe (Set Coord)
findSquare input (x, y) =
  let vec = turnRight $ (y - x)
      p1 = x + vec
      p2 = y + vec
   in if Set.member p1 input && Set.member p2 input
           then Just $ Set.fromList [x, y, p1, p2]
           else Nothing

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day03.in"
  let pairs = map tuple . combinations 2 $ Set.toList input
      allSquares = length . Set.fromList . mapMaybe (findSquare input)
      aligned (V2 x y, V2 a b) = y == b
  print . allSquares $ filter aligned pairs
  print $ allSquares pairs
        
parseInput :: String -> Set Coord
parseInput = Map.keysSet . parseAsciiMap f
  where
    f '#' = Just '#'
    f _ = Nothing

-- 281
-- 944
