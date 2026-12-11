module Day11 where

import Lib (binaryMinSearch)
import Data.List.Extra (sort)
import Data.Set (Set)
import qualified Data.Set as Set

data Acc
  = Add Int
  | Sub Int
  | AddTest Int (Int -> Bool)
  | SubTest Int (Int -> Bool)

runAcc :: Int -> Acc -> Int
runAcc acc = \case
  Add num -> acc + num
  Sub num -> num - acc
  AddTest num test -> if test acc then acc + num else acc
  SubTest num test -> if test acc then num - acc else acc

runPart2 :: [(Int, Int)] -> Acc -> [(Int, Int)]
runPart2 xs acc = reduce . sort $ concatMap (\x -> runInterval x acc) xs
  where
    reduce :: [(Int, Int)] -> [(Int, Int)]
    reduce [] = []
    reduce (x:[]) = [x]
    reduce ((from, to):(from', to'):rest)
      | to >= from' = reduce ((from, to'):rest)
      | to + 1 == from' = reduce ((from, to'):rest)
      | otherwise = (from, to) : reduce ((from', to'):rest)


    runInterval :: (Int, Int) -> Acc -> [(Int, Int)]
    runInterval (n', m') acc = case acc of
        Add num -> let (n, m) = (n' - num, m' - num)
                    in [(min n m, max n m)]
        Sub num -> let (n, m) = (num - n', num - m')
                    in [(min n m, max n m)]
        AddTest num test -> let (n, m) = (n' - num, m' - num)
                                one = findInterval test (min n m) (max n m)
                                two = findInterval (not . test) (min n' m') (max n' m')
                             in concat [one, two]
        SubTest num test -> let (n, m) = (num - n', num - m')
                                one = findInterval test (min n m) (max n m)
                                two = findInterval (not . test) (min n' m') (max n' m')
                             in concat [one, two]

    findInterval :: (Int -> Bool) -> Int -> Int -> [(Int, Int)]
    findInterval test from to
      | not (test from || test to) = []
      | test from && not (test to) = case binaryMinSearch (not . test) from to of
             Nothing -> []
             Just upper -> [(from, upper - 1)]
      | not (test from) && test to = case binaryMinSearch test from to of
            Nothing -> []
            Just lower -> [(lower, to)]
      | otherwise = [(from, to)]

main :: IO ()
main = do
  input <- parseAcc <$> readFile "../data/day11.in"
  print $ foldl runAcc 2026 input
  let width (x,y) = y - x + 1
  print . sum . map width . foldl runPart2 [(2026, 2026)] $ reverse input

-- 27248337
-- 207873533846238

parseAcc :: String -> [Acc]
parseAcc = map (f . words) . lines
  where
    f ["acc", "=", "acc", "+", num] = Add (read num)
    f ["acc", "=", "acc", "+", num, "if", "acc", pred, test] = 
      let p = if pred == "<" then (<) else (>) 
       in AddTest (read num) $ \acc -> p acc (read test)
    f ["acc", "=", num, "-", "acc"] = Sub $ read num
    f ["acc", "=", num, "-", "acc", "if", "acc", pred, test] =
      let p = if pred == "<" then (<) else (>) 
       in SubTest (read num) $ \acc -> p acc (read test)
    f xs = error ("Input: " <> show xs)

