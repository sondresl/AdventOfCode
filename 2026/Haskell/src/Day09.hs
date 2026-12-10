module Day09 where

import Lib (Point, parseAsciiMap, count)
import Linear (V2(..))
import Advent.Coord (north, east, south, west)
import Data.Maybe (listToMaybe, maybeToList)
import Control.Monad (guard, foldM)
import Data.List.Extra (sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

part1 :: Map Point Char -> Maybe (Map Point Char)
part1 input = go input
  where
    go mp = case foldM forcedPlacement mp (filter ((== '.') . snd) $ Map.toList mp) of
              Nothing -> Nothing
              Just mp' -> if mp == mp'
                  then Just mp
                  else go mp'

checkLoop :: Map Point Char -> Int
checkLoop mp = count id (go $ Map.filter (`notElem` ['.', '#']) mp)
  where
    go mp = case Map.minViewWithKey mp of
        Nothing -> []
        Just ((m, _), rest) -> let (isLoop, path) = loopDfs m
                                in isLoop : go (rest `Map.withoutKeys` path)
      where
        findNext :: Point -> Point -> Maybe Point
        findNext prev curr = case mp Map.! curr of
          '|' -> gen [north, south]
          '-' -> gen [east,  west ]
          'F' -> gen [south, east ]
          '7' -> gen [west,  south]
          'L' -> gen [north, east ]
          'J' -> gen [north, west ]
          where gen = listToMaybe . filter (`Map.member` mp) . filter (/= prev) . map (+ curr)

        loopDfs :: Point -> (Bool, Set Point)
        loopDfs start = case findNext start start of
            Nothing -> (False, Set.singleton start)
            Just n  -> go (Set.singleton start) start n
          where
            go path prev curr = case findNext prev curr of
              Nothing -> (False, path)
              Just next -> if next == start || next `Set.member` path
                then (True, path)
                else go (Set.insert curr path) curr next

part2 :: Map Point Char -> [Map Point Char]
part2 input = do
  mp <- maybeToList $ part1 input
  if not $ any (== '.') mp
    then do
      guard $ checkLoop mp == 1
      pure mp
    else do
      guard $ checkLoop mp == 0
      (pos, ch) <- concat . take 1 . filter (not . null) . sortOn length . map (tryPlacement mp) . filter ((== '.') . snd) $ Map.toList mp
      part2 (Map.insert pos ch mp)

forcedPlacement mp (pos, ch) | ch /= '.' = Just mp
forcedPlacement mp (pos, ch) = case [canUp, canRight, canDown, canLeft] of
    -- One or none true, invalid state
    xs | count id xs <= 1 -> Nothing
    -- Illegal!
    xs | count id [forcedWest, forcedEast, forcedNorth, forcedSouth] >= 3 -> Nothing
    -- Corner
    [False, True,  True,  False] -> Just $ Map.insert pos 'F' mp
    [True,  True,  False, False] -> Just $ Map.insert pos 'L' mp
    [True,  False, False, True ] -> Just $ Map.insert pos 'J' mp
    [False, False, True,  True ] -> Just $ Map.insert pos '7' mp
    [False, True,  False, True ] -> Just $ Map.insert pos '-' mp
    [True,  False, True,  False] -> Just $ Map.insert pos '|' mp
    -- Three with two forced
    xs | forcedWest  && forcedEast  -> Just $ Map.insert pos '-' mp
    xs | forcedWest  && forcedSouth -> Just $ Map.insert pos '7' mp
    xs | forcedSouth && forcedEast  -> Just $ Map.insert pos 'F' mp
    xs | forcedWest  && forcedNorth -> Just $ Map.insert pos 'J' mp
    xs | forcedSouth && forcedNorth -> Just $ Map.insert pos '|' mp
    xs | forcedNorth && forcedEast  -> Just $ Map.insert pos 'L' mp
    -- Nothing forced
    _ -> Just mp
  where
    char dir = Map.lookup (pos + dir) mp
    canUp    = maybe False id $ fmap (`elem` ['.', '|', '7', 'F']) (char north)
    canDown  = maybe False id $ fmap (`elem` ['.', '|', 'L', 'J']) (char south) 
    canLeft  = maybe False id $ fmap (`elem` ['.', '-', 'F', 'L']) (char west)
    canRight = maybe False id $ fmap (`elem` ['.', '-', '7', 'J']) (char east)
    forcedWest  = maybe False id $ fmap (`elem` ['F', '-', 'L']) (char west)
    forcedEast  = maybe False id $ fmap (`elem` ['J', '-', '7']) (char east)
    forcedSouth = maybe False id $ fmap (`elem` ['J', '|', 'L']) (char south)
    forcedNorth = maybe False id $ fmap (`elem` ['F', '|', '7']) (char north)

tryPlacement mp (pos, ch) | ch /= '.' = []
tryPlacement mp (pos, ch) = case [canUp, canRight, canDown, canLeft] of
  xs | forcedNorth -> concat [ if canDown  then [(pos, '|')] else []
                             , if canLeft  then [(pos, 'J')]  else []
                             , if canRight then [(pos, 'L')]  else []
                             ]
  xs | forcedSouth -> concat [ if canUp    then [(pos, '|')] else []
                             , if canLeft  then [(pos, '7')]  else []
                             , if canRight then [(pos, 'F')]  else []
                             ]
  xs | forcedEast  -> concat [ if canUp    then [(pos, 'L')] else []
                             , if canDown  then [(pos, 'F')] else []
                             , if canLeft  then [(pos, '-')]  else []
                             ]
  xs | forcedWest  -> concat [ if canUp    then [(pos, 'J')] else []
                             , if canDown  then [(pos, '7')] else []
                             , if canRight then [(pos, '-')]  else []
                             ]
  xs -> []
  where
    char dir = Map.lookup (pos + dir) mp
    canUp    = maybe False id $ fmap (`elem` ['.', '|', '7', 'F']) (char north)
    canDown  = maybe False id $ fmap (`elem` ['.', '|', 'L', 'J']) (char south) 
    canLeft  = maybe False id $ fmap (`elem` ['.', '-', 'F', 'L']) (char west)
    canRight = maybe False id $ fmap (`elem` ['.', '-', '7', 'J']) (char east)
    forcedWest  = maybe False id $ fmap (`elem` ['F', '-', 'L']) (char west)
    forcedEast  = maybe False id $ fmap (`elem` ['J', '-', '7']) (char east)
    forcedSouth = maybe False id $ fmap (`elem` ['J', '|', 'L']) (char south)
    forcedNorth = maybe False id $ fmap (`elem` ['F', '|', '7']) (char north)

main :: IO ()
main = do
  input <- parseAsciiMap Just <$> readFile "../data/day09.in"
  let Just p1 = part1 input
  print $ printTime p1
  print $ printTime <$> (listToMaybe $ part2 input)

-- 8126432078
-- 8780638291

printTime :: Map Point Char -> Int
printTime = sum . map go . filter ((`notElem` ['.', '#']) . snd) . Map.toList
  where
    go (V2 x y, ch) = (1 + x * 1000 + y) * val ch
    val '|' = 2
    val '-' = 3
    val 'F' = 5
    val '7' = 7
    val 'L' = 11
    val 'J' = 13

