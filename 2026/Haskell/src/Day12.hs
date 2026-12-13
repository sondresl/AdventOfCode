module Day12 where

import Lib (parseAsciiMap, Point, findBounds, ordinalNeighbours)
import Linear (V2(..))
import Advent.Search (dijkstra)
import Advent.Coord (north, west, east, south)
import Data.Maybe (catMaybes)
import Data.List.Extra (splitOn, chunksOf)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.MemoTrie (memo2)

data From
  = North | East | South | West
  deriving (Show, Eq, Ord)

data Dirs
  = LeftRight
  | LeftTop
  | LeftBot
  | TopRight
  | TopBot
  | BotRight
  deriving (Show, Eq, Ord)

type Maps = (Map Char (Map Point Char), Map Char (Map Point Char))
type Depth = Int

solve :: Maps -> Char -> Depth -> Map Dirs (Maybe Int)
solve input = table
  where
    table = memo2 (solve' table input)

    solve' :: (Char -> Depth -> Map Dirs (Maybe Int)) -> Maps -> Char -> Depth -> Map Dirs (Maybe Int)
    solve' _ (_, mun) ch 0 = steps
      where
        mp = mun Map.! ch
        -- Exits / Entrances
        (0, 0, maxX, maxY) = findBounds $ Map.keys mp
        top   = V2 (maxX `div` 2) 0
        bot   = V2 (maxX `div` 2) maxY
        left  = V2 0 (maxY `div` 2)
        right = V2 maxX (maxY `div` 2)
        -- Search
        next = map (1,) . filter ((== Just '.') . (`Map.lookup` mp)) . ordinalNeighbours
        fromLeft = dijkstra next [left]
        fromTop  = dijkstra next [top]
        fromBot  = dijkstra next [bot]
        -- Steps
        steps = Map.fromList [
            (LeftRight, (+1) <$> Map.lookup right fromLeft)
          , (LeftTop,   (+1) <$> Map.lookup top fromLeft)
          , (LeftBot,   (+1) <$> Map.lookup bot fromLeft)
          , (TopRight,  (+1) <$> Map.lookup right fromTop)
          , (TopBot,    (+1) <$> Map.lookup bot fromTop)
          , (BotRight,  (+1) <$> Map.lookup right fromBot)
          ]
    solve' self (rec, _) ch n = steps
      where
        mp = rec Map.! ch
        -- Exits / Entrances
        (0, 0, maxX, maxY) = findBounds $ Map.keys mp
        top   = V2 (maxX `div` 2) 0
        bot   = V2 (maxX `div` 2) maxY
        left  = V2 0 (maxY `div` 2)
        right = V2 maxX (maxY `div` 2)
        -- Search
        next (pos, _) | Map.notMember pos mp = []
        next (pos, from) =
          let mp' = self (mp Map.! pos) (n - 1)
              go d f k = (, (pos + d, f)) <$> mp' Map.! k
           in catMaybes $ case from of
             West  -> [ go north South LeftTop,  go south North LeftBot,  go east West LeftRight ]
             East  -> [ go north South TopRight, go south North BotRight, go west East LeftRight ]
             North -> [ go east  West  TopRight, go south North TopBot,   go west East LeftTop   ]
             South -> [ go west  East  LeftBot,  go north South TopBot,   go east West BotRight  ]
        fromLeft = dijkstra next [(left, West)]
        fromTop  = dijkstra next [(top,  North)]
        fromBot  = dijkstra next [(bot,  South)]
        -- Costs
        steps = Map.fromList [
            (LeftRight, Map.lookup (right + east,  West)  fromLeft)
          , (LeftTop,   Map.lookup (top   + north, South) fromLeft)
          , (LeftBot,   Map.lookup (bot   + south, North) fromLeft)
          , (TopRight,  Map.lookup (right + east,  West)  fromTop)
          , (TopBot,    Map.lookup (bot   + south, North) fromTop)
          , (BotRight,  Map.lookup (right + east,  West)  fromBot)
          ]

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day12.in"
  -- Subtract 1 because we do not count the very first step into the maze
  print . fmap (subtract 1) . (Map.! LeftRight) $ solve input 'T' 9

-- 969026638395306

parseInput :: String -> (Map Char (Map Point Char), Map Char (Map Point Char))
parseInput = g . unzip . map f . chunksOf 3 . splitOn "\n\n"
  where
    g (rec, mun) = (Map.unions rec, Map.unions mun)
    f [a,b,c] = let n = name $ words $ filter (`notElem` ['"', ':']) a
                 in ( Map.singleton n (parseAsciiMap Just b)
                    , Map.singleton n (parseAsciiMap Just c)
                    )
    name ["Room", ch] = head ch
