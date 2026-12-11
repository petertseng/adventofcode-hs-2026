{-# LANGUAGE TupleSections #-}

import AdventOfCode (readInputFile)

import Control.Arrow ((***))
import Data.List (foldl')
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Tuple (swap)

data Op = Plus Int | Minus Int
type Inst = (Op, Maybe (Ordering, Int))
type Interval = (Maybe Int, Maybe Int)

fwdInt :: Int -> Inst -> Int
fwdInt acc (op, cmp) = if ok then acc' else acc
  where ok = maybe True (\(o, n) -> compare acc n == o) cmp
        acc' = case op of
          Plus n -> acc + n
          Minus n -> n - acc

fwdInterval :: Map Interval Int -> Inst -> Map Interval Int
fwdInterval m (op, cmp) = Map.unionWith (+) affected' unaffected
  where annotatedSplit (k, v) = fmap2 (, v) (split k)
        split i@(l, r) = case cmp of
          Just (LT, n) -> if maybe False (< n) r then (Just i, Nothing) else if maybe False (>= n) l then (Nothing, Just i) else (Just (l, Just (n - 1)), Just (Just n, r))
          Just (GT, n) -> if maybe False (> n) l then (Just i, Nothing) else if maybe False (<= n) r then (Nothing, Just i) else (Just (Just (n + 1), r), Just (l, Just n))
          Just (EQ, _) -> error "never happens"
          Nothing -> error "happens but isNothing means we don't reach this branch"
        (affected, unaffected) = if isNothing cmp then (m, Map.empty) else let mc = Map.fromListWith (+) . catMaybes in (mc *** mc) (unzip (map annotatedSplit (Map.assocs m)))
        affected' = case op of
          Plus n -> Map.mapKeysMonotonic (fmap2 (+ n)) affected
          Minus n -> Map.mapKeys (fmap2 (n -) . swap) affected
        fmap2 f = fmap f *** fmap f

inst :: String -> Inst
inst s = (i, c)
  where i = case take 5 (words s) of
          ["acc", "=", "acc", "+", a] -> Plus (read a)
          ["acc", "=", a, "-", "acc"] -> Minus (read a)
          _ -> error ("bad inst " ++ s)
        c = case drop 5 (words s) of
          [] -> Nothing
          ["if", "acc", "<", a] -> Just (LT, read a)
          ["if", "acc", ">", a] -> Just (GT, read a)
          _ -> error ("bad cmp " ++ s)

main :: IO ()
main = do
  s <- readInputFile
  let prog = map inst (lines s)
  print (foldl' fwdInt 2026 prog)
  let intervals = foldl' fwdInterval (Map.singleton (Nothing, Nothing) 1) prog
  print (sum [v | ((l, r), v) <- Map.assocs intervals, fromMaybe minBound l <= 2026 && 2026 <= fromMaybe maxBound r])
