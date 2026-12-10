module Day05 where

import Lib (fixedPoint)
import Data.Set (Set)
import qualified Data.Set as Set
import Numeric (showOct)
import Data.Monoid

data Button
  = Append Int
  | Mult Int
  | Add Int
  | Div Int
  | Replace Char Char
  | Oct
  | Bksp
  deriving (Show, Eq)

applyButton :: Button -> Int -> Int
applyButton (Append n)    = (+ n) . (* 10)
applyButton (Mult n)      = (* n)
applyButton (Add n)       = (+ n)
applyButton (Div n)       = (flip safeDiv n)
applyButton (Replace n m) = read . map (\x -> if x == n then m else x) . show
applyButton Oct           = read . flip showOct ""
applyButton Bksp          = (flip safeDiv 10)

safeDiv :: Int -> Int -> Int
safeDiv x y = if y == 0 then 0 else x `div` y

solve :: [Button] -> [Set Int]
solve buttons = go Set.empty (Set.singleton 0)
  where
    press n = foldMap (Set.singleton . (`applyButton` n)) buttons
    pressAll buttons is = Set.filter (<= 9999) $ foldMap press is
    go seen new | Set.null new = []
    go seen new = new : go seen' new'
      where seen' = seen <> new
            new' = pressAll buttons new Set.\\ seen'

main :: IO ()
main = do
  let input = [Replace '0' '7', Div 2, Append 1, Mult 8, Replace '1' '9', Oct, Mult 7, Bksp, Append 3]
      xs = solve input
  print . sum . map sum . take 4                 $ xs
  print . sum . map sum . takeWhile (not . null) $ xs

-- 14502
-- 41934935
