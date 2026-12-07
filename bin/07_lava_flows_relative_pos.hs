import AdventOfCode (readInputFile)
import AdventOfCode.Split (splitOnOne)

import Control.Arrow ((***), first, second)
import Control.Monad (foldM, when)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray (newListArray, readArray, writeArray)
import Data.Array.ST (STArray)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.Ratio (denominator, numerator)
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import Data.Traversable (for)

type Pos = (Int, Int)
type RatPos = (Rational, Rational)
data Loc = Known Pos | Relative (Int, Int) String | Between String String

pos :: [(String, Loc)] -> Map String Pos
pos pairs = m
  where m = Map.fromList (map (second f) pairs)
        f (Known p) = p
        f (Relative (dy, dx) b) = let (y, x) = m Map.! b in (y + dy, x + dx)
        f (Between a b) = ((ya + yb) `quot` 2, (xa + xb) `quot` 2)
          where (ya, xa) = m Map.! a
                (yb, xb) = m Map.! b

solve :: Int -> Int -> [(IntMap Rational, (Rational, Rational))] -> Maybe (Rational, Rational)
solve n goal rows0 = runST $ do
  a <- newListArray (1, length rows0) (map (first (IntMap.filter (/= 0))) rows0) :: ST s (STArray s Int (IntMap Rational, (Rational, Rational)))
  pivotRowRef <- newSTRef 1
  pivotColsRef <- newSTRef []

  for_ [1 .. n] $ \col -> do
    pivotRow <- readSTRef pivotRowRef
    maybePivot <- findM (\r -> do
        (vars, _) <- readArray a r
        return (col `IntMap.member` vars)
      ) [pivotRow .. length rows0]
    for_ maybePivot $ \pivot -> do
      swap1 <- readArray a pivot
      swap2 <- readArray a pivotRow
      writeArray a pivotRow swap1
      writeArray a pivot swap2
      (prowVar, prowPos) <- readArray a pivotRow
      let pivotValue = prowVar IntMap.! col
      for_ [pivotRow + 1 .. length rows0] $ \r -> do
        (rowVar, rowPos) <- readArray a r
        for_ (IntMap.lookup col rowVar) $ \factor -> do
          let mult = factor / pivotValue
              elim = IntMap.delete col (IntMap.map (* (-mult)) prowVar)
              rowVar' = IntMap.filter (/= 0) (IntMap.unionWith (+) (IntMap.delete col rowVar) elim)
              rowPos' = rowPos `vminus` vscale mult prowPos
          writeArray a r (rowVar', rowPos')
      modifySTRef' pivotColsRef (col:)
      modifySTRef' pivotRowRef succ

  for_ [1 .. length rows0] $ \r -> do
    (vars, (y, x)) <- readArray a r
    when (IntMap.null vars && (y /= 0 || x /= 0)) $
      error "inconsistent"

  -- back substitution
  pivotCols <- fmap reverse (readSTRef pivotColsRef)

  let k = length pivotCols

  for_ (reverse (zip pivotCols [1 .. k])) $ \(col, i) -> do
    (vars, aipos) <- readArray a i

    pos' <- foldM (\acc j -> do
      -- this !! was surprisingly faster than (drop i (zip [1..] pivotCols))
      let c = pivotCols !! (j - 1)
      case IntMap.lookup c vars of
        Nothing -> return acc
        Just factor -> do
          (_, ajPos) <- readArray a j
          return (acc `vminus` vscale factor ajPos)
      ) aipos [i + 1 .. k]

    let divisor = vars IntMap.! col
    writeArray a i (vars, vscale (1 / divisor) pos')

  let colmap = IntMap.fromList (zip pivotCols [1..])
  for (IntMap.lookup goal colmap) $ fmap snd . readArray a

row :: (String, Loc) -> (Map String Rational, (Rational, Rational))
row (a, Known (y, x)) = (Map.singleton a 1, (fromIntegral y, fromIntegral x))
row (a, Relative (dy, dx) b) = (Map.fromList [(a, 1), (b, -1)], (fromIntegral dy, fromIntegral dx))
row (a, Between b c) = (Map.fromList [(a, 2), (b, -1), (c, -1)], (0, 0))

vminus :: RatPos -> RatPos -> RatPos
vminus (y1, x1) (y2, x2) = (y1 - y2, x1 - x2)

vscale :: Rational -> RatPos -> RatPos
vscale m (y1, x1) = (m * y1, m * x1)

whole :: Rational -> Integer
whole r | denominator r == 1 = numerator r
whole r = error (show r ++ " not whole")

findM :: Monad m => (a -> m Bool) -> [a] -> m (Maybe a)
findM _ [] = pure Nothing
findM p (x:xs) = do
  ok <- p x
  if ok then pure (Just x) else findM p xs

names :: (String, Loc) -> [String]
names (a, Known _) = [a]
names (a, Relative _ b) = [a, b]
names (a, Between b c) = [a, b, c]

loc :: String -> (String, Loc)
loc line = case words line of
  [a, "is", "at", l] -> (a, Known ((read *** read) (splitOnOne ',' l)))
  [a, "is", d, "from", b] -> (a, Relative ((readPlus *** readPlus) (splitOnOne ',' d)) b)
    where readPlus ('+':s) = read s
          readPlus s = read s
  [a, "is", "between", b, "and", c] -> (a, Between b c)
  _ -> error (line ++ " not a loc")

main :: IO ()
main = do
  s <- readInputFile
  let locs = map loc (lines s)
      poses = pos locs
      (y1, x1) = poses Map.! "SHOVEL"
  putStrLn (show y1 ++ ',' : show x1)
  let sample = length locs == 8
      uniqName = nubOrd (concatMap names locs)
      varid = Map.fromList (zip uniqName [1..])
      rows = map row locs
      rows' = map (first (IntMap.fromList . (map (first (varid Map.!)) . Map.assocs))) rows
      goal = if sample then "SHOVEL" else "X"
  case solve (length uniqName) (varid Map.! goal) rows' of
    Nothing -> putStrLn "no"
    Just (ry, rx) -> putStrLn (show (whole ry) ++ ',' : show (whole rx))
