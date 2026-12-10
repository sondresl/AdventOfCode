module Day07 where

import Data.SBV
import Lib
import Linear(V2(..))
import Advent.Coord
import Data.Maybe
import Control.Lens
import Control.Monad
import Control.Monad.State
import Data.List.Extra
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

part1 :: Map String [Parse] -> String -> Maybe Coord
part1 input t = go =<< Map.lookup t input
  where
    go rules = listToMaybe $ mapMaybe go' rules
    go' (At c) = Just c
    go' (From pos c) = do
      pos' <- go =<< Map.lookup pos input
      Just $ pos' + c
    go' (Between from to) = do
      from' <- go =<< Map.lookup from input
      to' <- go =<< Map.lookup to input
      let V2 x y = to' - from'
      Just $ from' + V2 (x `div` 2) (y `div` 2)

main :: IO ()
main = do
  input <- parseInput <$> readFile "../data/day07.in"
  print $ part1 input "SHOVEL"
  print =<< solveSym input "X"

-- 17123,16607
-- 15118,10591

type Sym = StateT (Map String (SReal, SReal)) Symbolic

encode :: Map String [Parse] -> Sym ()
encode input =
  forM_ (Map.toList input) $ \(name, ps) ->
    mapM_ (rules name) ps
  where
    var :: String -> Sym (SReal, SReal)
    var k = do
      env <- get
      case Map.lookup k env of
        Just v -> pure v
        Nothing -> do
          x <- lift $ sReal (k <> "_x")
          y <- lift $ sReal (k <> "_y")
          modify $ Map.insert k (x, y)
          pure (x, y)

    rules :: String -> Parse -> Sym ()
    rules k (At (V2 x y)) = do
      (kx, ky) <- var k
      lift $ constrain $ kx .== literal (fromIntegral x)
      lift $ constrain $ ky .== literal (fromIntegral y)
    rules k (From name (V2 x y)) = do
      (kx, ky) <- var k
      (nx, ny) <- var name
      lift $ constrain $ kx .== nx + literal (fromIntegral x)
      lift $ constrain $ ky .== ny + literal (fromIntegral y)
    rules k (Between from to) = do
      (kx, ky) <- var k
      (fx, fy) <- var from
      (tx, ty) <- var to
      lift $ constrain $ 2 * kx .== fx + tx
      lift $ constrain $ 2 * ky .== fy + ty

solveSym :: Map String [Parse] -> String -> IO (Maybe (Integer, Integer))
solveSym input target = do
  res <- sat $ evalStateT (encode input) Map.empty
  let val k = round . toRational <$> (getModelValue k res :: Maybe AlgReal)
  pure $ (,) <$> val (target <> "_x") <*> val (target <> "_y")

data Parse
  = At Coord
  | From String Coord
  | Between String String
  deriving (Show, Eq, Ord)

parseInput :: String -> Map String [Parse]
parseInput = Map.unionsWith (<>) . map (f . words) . lines
  where
    f [name, "is", "at", loc] = 
      let [a,b] = splitOn "," $ filter (/= '+') loc 
       in Map.singleton name [At (V2 (read a) (read b))]
    f [name, "is", loc, "from", other] = 
      let [a,b] = map (read @Int) $ splitOn "," $ filter (/= '+') loc 
       in Map.singleton name [From other (V2 a b)]
    f [name, "is", "between", from, "and", to] = 
        Map.singleton name [Between from to]
