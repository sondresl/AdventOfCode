module Day02 where

import Lib (rotate)
import Data.List.Extra (sort)
import Data.Map (Map)
import qualified Data.Map as Map

-- red (r), orange (o), yellow (y), green (g), blue (b), and violet (v)

distances :: Map (Color, Color) Int
distances = start <> foldMap rest combos
  where
    start = Map.fromList [ ((c, c), 6) | c <- def ]
    def = [Red, Orange, Yellow, Green, Blue, Violet]
    combos = take 6 $ iterate (rotate 1) def
    rest v = Map.fromList $ do
      let from = head v
      (to, len) <- zip (tail v) [1..]
      pure $ ((from, to), len)

-- Order by longest length to next color
data Color
  = Red
  | Violet
  | Blue
  | Green
  | Yellow
  | Orange
  deriving (Show, Eq, Ord)

runProgram :: [Color] -> Int
runProgram = snd . foldl go (Red, 0)
  where
    go (pos, count) next =
      let dist = distances Map.! (pos, next)
       in (next, count + dist)

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day02.in"
  print $ runProgram input
  print $ runProgram $ sort input

parseInput :: String -> [Color]
parseInput = map f . init
  where
    f 'r' = Red
    f 'o' = Orange
    f 'y' = Yellow
    f 'g' = Green
    f 'b' = Blue
    f 'v' = Violet

-- 3415
-- 5467
