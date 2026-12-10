{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TupleSections #-}

import AdventOfCode (readInputFile)

import Control.Applicative ((<|>))
import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Array.MArray (newArray, newListArray, readArray, writeArray)
import Data.Array.ST (STUArray, runSTUArray)
import Data.Array.Unboxed ((!), UArray)
import Data.Bits ((.&.), popCount)
import Data.Foldable (for_)
import Data.Function (on)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (elemIndices)
import Data.Maybe (catMaybes, fromMaybe)

up, down, left, right :: Int
up = 1
down = 2
left = 4
right = 8

dirs, opps :: [Int]
dirs = [up, down, left, right]
opps = [down, up, right, left]

deduce :: Int -> Bool -> (IntMap Int, IntSet) -> (IntMap Int, IntSet)
deduce width useGroups (known, unknown) = (IntMap.union known newKnowns, unknown IntSet.\\ IntMap.keysSet newKnowns)
  where newKnowns = IntMap.fromAscList (catMaybes [fmap (pos, ) (deduce1 pos) | pos <- IntSet.elems unknown])
        deduce1 pos = deduce1' dirCanConnect <|> (if useGroups && count (== Just True) dirCanConnect == 1 then deduce1' (zipWith notSameGroup dirs dirCanConnect) else Nothing)
          where notSameGroup dir = (<|> if grp ! move width dir pos == grp ! pos then Just False else Nothing)
                dirCanConnect = [fmap ((== opp) . (.&. opp)) (look (move width dir pos)) | (dir, opp) <- zip dirs opps]
                look p = if p `IntSet.member` unknown then Nothing else Just (fromMaybe 0 (IntMap.lookup p known))
        deduce1' looks = mkfrom2 (Just True) looks <|> fmap (15 -) (mkfrom2 (Just False) looks)
        mkfrom2 x xs = if length idxs == 2 then Just (sum (map (dirs !!) idxs)) else Nothing
          where idxs = elemIndices x xs
        grp = groups (IntMap.keys known ++ IntSet.elems unknown) (concatMap pair (IntMap.assocs known))
        pair (pos, myDirs) = [(pos, move width dir pos) | dir <- dirs, myDirs .&. dir == dir]

groups :: [Int] -> [(Int, Int)] -> UArray Int Int
groups points pairs = runSTUArray $ do
  let bounds = (minimum points, maximum points)
  parent <- newListArray bounds [fst bounds .. snd bounds] :: ST s (STUArray s Int Int)
  rank   <- newArray bounds 0 :: ST s (STUArray s Int Int)

  let find x = do
        parX <- readArray parent x
        if x /= parX
          then do
            parParX <- find parX
            writeArray parent x parParX
            return parParX
          else return x

  let union x y = do
        parX <- find x
        parY <- find y
        when (parX /= parY) $ do
          rankX <- readArray rank parX
          rankY <- readArray rank parY
          case compare rankX rankY of
            LT -> writeArray parent parX parY
            GT -> writeArray parent parY parX
            EQ -> do
              writeArray parent parY parX
              writeArray rank parX (rankX + 1)
        return (parX /= parY)

  for_ pairs (uncurry union)
  for_ points find
  return parent

move :: Int -> Int -> Int -> Int
move width dir pos | dir == up = pos - width
                   | dir == down = pos + width
                   | dir == left = pos - 1
                   | dir == right = pos + 1
                   | otherwise = error ("bad direction " ++ show dir)

printTime :: Int -> (Int, Int) -> Int
printTime width (pos, c) = (1 + y + 1000 * x) * base
  where base = case c of
          3 -> 2
          12 -> 3
          10 -> 5
          6 -> 7
          9 -> 11
          5 -> 13
          _ -> 0
        (y, x) = pos `quotRem` width

enumGridFlat :: [[a]] -> [(Int, a)]
enumGridFlat = concat . zipWith enumRow [0..]
  where enumRow y xs = let w = length xs in zipWith (\x cell -> (y * w + x, cell)) [0..] xs

uniform :: Eq b => (a -> b) -> [a] -> b
uniform _ [] = error "empty uniform"
uniform f (x:xs) | any ((/= f x) . f) xs = error "inconsistent uniform"
uniform f (x:_) = f x

count :: (a -> Bool) -> [a] -> Int
count f = length . filter f

until2 :: (a -> a -> Bool) -> (a -> a) -> a -> (a, a)
until2 p f x = let x' = f x in if p x x' then (x, x') else until2 p f x'

pipe :: Char -> Int
pipe '#' = 0
pipe '.' = up + down + left + right
pipe '|' = up + down
pipe '-' = left + right
pipe 'F' = down + right
pipe '7' = down + left
pipe 'L' = up + right
pipe 'J' = up + left
pipe c = error (c : " not a pipe")

main :: IO ()
main = do
  s <- readInputFile
  -- append '#' to prevent +/- 1 from wrapping around lines
  let g = enumGridFlat (map (map pipe . (++ "#")) (lines s))
      width = uniform length (lines s) + 1
      known = IntMap.fromAscList [(p, c) | (p, c) <- g, popCount c <= 2]
      unknown = IntSet.fromAscList [p | (p, c) <- g, popCount c > 2]
      (start2@(known2, _), _) = until2 ((==) `on` (IntMap.size . fst)) (deduce width False) (known, unknown)
  print (sum (map (printTime width) (IntMap.assocs known2)))
  let ((known3, _), _) = until2 ((==) `on` (IntMap.size . fst)) (deduce width True) start2
  print (sum (map (printTime width) (IntMap.assocs known3)))
