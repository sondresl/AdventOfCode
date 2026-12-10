module Day08 where

import Lib (iterateMaybe, binaryMinSearch)
import Data.List.Extra (find)

part1 :: (String, Int, Int) -> String
part1 (seed, start, len) = take len . drop (start - 1) . head . dropWhile ((< start + len) . length) $ scanl extend seed [1..]
  where
    extend str n = str <> new
      where
        new = reverse . take n $ drop (n - 1) str

step :: (String, Int, Int) -> Maybe (String, Int, Int)
step (seed, start, len) = case binaryMinSearch (\n -> strLen (length seed) n > start + len) 100 1000000000 of
     Nothing -> Nothing
     Just st -> 
      let bigLen = strLen (length seed) st
          distToEnd = bigLen - (start + len) + 1
       in Just (seed, st + distToEnd, len)
  where
    strLen start n = start + (n * (n + 1)) `div` 2

main :: IO ()
main = do
  let input@(seed, start, len) = ("mrsnwqfb", 1631, 16)
  putStrLn $ part1 input
  let multiple = 100000000000000
  putStrLn . reverse . part1 . last . take 4 $ iterateMaybe step (seed, start + multiple, len)

-- swnsfqwnmbfqwrwn
-- smbwqfsnrsmbfqnw
