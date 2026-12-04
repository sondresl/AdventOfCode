module Day04 where

import Lib (everyNth)
import Data.Maybe (mapMaybe)
import Data.List (tails)
import Data.List.Extra (chunksOf, transpose, nub, find)

barcode :: String -> Maybe Int
barcode inp = find validBarcode [1..length inp]
  where
    valid skip inp = let every = filter (/= '?') $ everyNth skip inp
                      in length every <= 1 || all (== head every) every
    validBarcode n = all (valid n) (take n $ tails inp)

main :: IO ()
main = do
  input <- lines <$> readFile "../data/day04.in"
  print $ fmap sum $ traverse barcode input 
  print $ barcode $ concat input

-- 7862
-- 1749
