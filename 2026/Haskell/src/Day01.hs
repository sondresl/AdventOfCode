module Day01 where

import Data.List.Extra (sortOn)
import Data.Map (Map)
import qualified Data.Map as Map

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day01.in"
  let vs = map fst . sortOn snd . Map.toList $ input
  let solve = product . take 3
  print . solve . reverse $ vs
  print . solve $ vs

parseInput :: String -> Map Int Int
parseInput = Map.fromListWith (+) . map (,1) . map (read @Int) . lines

