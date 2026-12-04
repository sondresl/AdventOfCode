module Day03 where

import Lib (parseAsciiMap, tuple, combinations, count)
import Linear(V2(..))
import Advent.Coord (turnRight, Coord)
import Data.Maybe (mapMaybe)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

findSquare :: Set Coord -> (Coord, Coord) -> Bool
findSquare input (x, y) =
  let vec = turnRight $ (y - x)
      p1 = x + vec
      p2 = y + vec
   in Set.member p1 input && Set.member p2 input

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day03.in"
  let pairs f = filter f . map tuple . combinations 2 $ Set.toList input
      allSquares = count (findSquare input)
      aligned (V2 x y, V2 a b) = y == b
      toRight (V2 x y, V2 a b) = y < b
  print . allSquares $ pairs aligned
  print . allSquares $ pairs toRight
        
parseInput :: String -> Set Coord
parseInput = Map.keysSet . parseAsciiMap f
  where
    f '#' = Just '#'
    f _ = Nothing

-- 281
-- 944
