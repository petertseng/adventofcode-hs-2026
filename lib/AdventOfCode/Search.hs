{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module AdventOfCode.Search (
  astar,
  astarInt,
  astarPaths,
  astarPathsInt,
  bfs,
) where

import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (foldl')
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

bfs :: Ord a => (a -> [a]) -> (a -> Bool) -> [a] -> [Either Int (Int, a)]
bfs neigh goal starts = bfs' 0 Set.empty (Set.fromList starts)
  where bfs' gen _ s | Set.null s = [Left (gen - 1)]
        bfs' gen seen front = map (Right . (gen,)) goals ++ bfs' (gen + 1) seen' front'
          where goals = filter goal (Set.toList front)
                seen' = seen `Set.union` front
                front' = Set.fromList (concatMap (filter (`Set.notMember` seen') . neigh) front)

astar :: forall a. Ord a => (a -> [(Int, a)]) -> (a -> Int) -> (a -> Bool) -> a -> [(Int, a)]
astar neigh heur goal start = astar' Set.empty (pqSingleton (heur start) (0, start))
  where astar' known tentative = case pqPop tentative of
          Just ((dist, cur), tent) -> expand known dist cur tent
          Nothing -> []
        expand :: Set a -> Int -> a -> PQ (Int, a) -> [(Int, a)]
        expand known _ current tentative | current `Set.member` known = astar' known tentative
        expand known dist current tentative = if goal current then (dist, current) : rest else rest
          where rest = astar' (Set.insert current known) tentative'
                tentative' = pqUnion tentative (map estimateDist (filter unknown (neigh current)))
                unknown (_, n) = n `Set.notMember` known
                estimateDist (stepDist, n) = (dist + stepDist + heur n, (dist + stepDist, n))

astarInt :: forall a. (a -> Int) -> (a -> [(Int, a)]) -> (a -> Int) -> (a -> Bool) -> a -> [(Int, a)]
astarInt compress neigh heur goal start = astar' IntSet.empty (pqSingleton (heur start) (0, start))
  where astar' known tentative = case pqPop tentative of
          Just ((dist, cur), tent) -> expand known dist cur tent
          Nothing -> []
        expand :: IntSet -> Int -> a -> PQ (Int, a) -> [(Int, a)]
        expand known _ current tentative | compress current `IntSet.member` known = astar' known tentative
        expand known dist current tentative = if goal current then (dist, current) : rest else rest
          where rest = astar' (IntSet.insert (compress current) known) tentative'
                tentative' = pqUnion tentative (map estimateDist (filter unknown (neigh current)))
                unknown (_, n) = compress n `IntSet.notMember` known
                estimateDist (stepDist, n) = (dist + stepDist + heur n, (dist + stepDist, n))

astarPaths :: forall a. Ord a => (a -> [(Int, a)]) -> (a -> Int) -> (a -> Bool) -> a -> [(Int, [[a]])]
astarPaths neigh heur goal start = astar' Set.empty Map.empty (pqSingleton (heur start) (0, start))
  where astar' known prev tentative = case pqPop tentative of
          Just ((dist, cur), tent) -> expand known prev dist cur tent
          Nothing -> []
        expand :: Set a -> Map a (Int, [a]) -> Int -> a -> PQ (Int, a) -> [(Int, [[a]])]
        expand known prev _ current tentative | current `Set.member` known = astar' known prev tentative
        expand known prev dist current tentative = if goal current then (dist, paths prev current) : rest else rest
          where rest = astar' (Set.insert current known) prev' tentative'
                news = filter unknown (neigh current)
                prev' = foldl' bestDist prev news
                bestDist m (stepDist, n) = case Map.lookup n m of
                  Nothing -> Map.insert n (dist + stepDist, [current]) m
                  Just (d, _) | d > dist + stepDist -> Map.insert n (dist + stepDist, [current]) m
                  Just (d, ns) | d == dist + stepDist -> Map.insert n (d, current : ns) m
                  Just (_, _) -> m
                tentative' = pqUnion tentative (map estimateDist (filter unknown (neigh current)))
                unknown (_, n) = n `Set.notMember` known
                estimateDist (stepDist, n) = (dist + stepDist + heur n, (dist + stepDist, n))
        paths :: Map a (b, [a]) -> a -> [[a]]
        paths prev n = case Map.lookup n prev of
          Nothing -> [[n]]
          Just (_, ns) -> concatMap (map (n:) . paths prev) ns

astarPathsInt :: forall a. (a -> Int) -> (a -> [(Int, a)]) -> (a -> Int) -> (a -> Bool) -> a -> [(Int, [[a]])]
astarPathsInt compress neigh heur goal start = astar' IntSet.empty IntMap.empty (pqSingleton (heur start) (0, start))
  where astar' known prev tentative = case pqPop tentative of
          Just ((dist, cur), tent) -> expand known prev dist cur tent
          Nothing -> []
        expand :: IntSet -> IntMap (Int, [a]) -> Int -> a -> PQ (Int, a) -> [(Int, [[a]])]
        expand known prev _ current tentative | compress current `IntSet.member` known = astar' known prev tentative
        expand known prev dist current tentative = if goal current then (dist, paths prev current) : rest else rest
          where rest = astar' (IntSet.insert (compress current) known) prev' tentative'
                news = filter unknown (neigh current)
                prev' = foldl' bestDist prev news
                bestDist m (stepDist, n) = case IntMap.lookup (compress n) m of
                  Nothing -> IntMap.insert (compress n) (dist + stepDist, [current]) m
                  Just (d, _) | d > dist + stepDist -> IntMap.insert (compress n) (dist + stepDist, [current]) m
                  Just (d, ns) | d == dist + stepDist -> IntMap.insert (compress n) (d, current : ns) m
                  Just (_, _) -> m
                tentative' = pqUnion tentative (map estimateDist (filter unknown (neigh current)))
                unknown (_, n) = compress n `IntSet.notMember` known
                estimateDist (stepDist, n) = (dist + stepDist + heur n, (dist + stepDist, n))
        paths :: IntMap (b, [a]) -> a -> [[a]]
        paths prev n = case IntMap.lookup (compress n) prev of
          Nothing -> [[n]]
          Just (_, ns) -> concatMap (map (n:) . paths prev) ns

type PQ a = (Int, [a], IntMap [a])

pqSingleton :: Int -> a -> PQ a
pqSingleton pri x = (pri, [x], IntMap.empty)

pqInsert :: Int -> a -> PQ a -> PQ a
pqInsert pri _ (curPri, _, _) | pri < curPri = error ("non-monotonic add " ++ show pri ++ " vs " ++ show curPri)
pqInsert pri x (curPri, xs, qs) | pri == curPri = (curPri, x:xs, qs)
pqInsert pri x (curPri, xs, qs) = (curPri, xs, IntMap.alter (maybe (Just [x]) (Just . (x:))) pri qs)

pqUnion :: PQ a -> [(Int, a)] -> PQ a
pqUnion = foldl' (\pq' (pri, x) -> pqInsert pri x pq')

pqPop :: PQ a -> Maybe (a, PQ a)
pqPop (pri, x:xs, qs) = Just (x, (pri, xs, qs))
pqPop (_, [], qs) = case IntMap.minViewWithKey qs of
  Nothing -> Nothing
  Just ((pri', []), _) -> error ("bad queue " ++ show pri')
  Just ((pri', x:xs), qs') -> Just (x, (pri', xs, qs'))
