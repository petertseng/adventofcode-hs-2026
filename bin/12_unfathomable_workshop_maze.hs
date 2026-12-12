{-# LANGUAGE FlexibleContexts #-}

import AdventOfCode (readInputFile)
import AdventOfCode.Search (astarPathsInt, bfs)
import AdventOfCode.Split (splitOn)

import Data.Array.Unboxed ((!), UArray, listArray)
import Data.Bits ((.&.), (.|.), bit, complement, countTrailingZeros, testBit)
import Data.Either (rights)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.List (tails)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (maybeToList)
import Data.Tuple (swap)

type Room = (UArray Int Char, UArray Int Bool)
data Dir = U | D | L | R deriving (Enum, Eq, Ord, Show)

distMund :: Int -> Room -> IntMap Int
distMund sz (_, mundwalk) = IntMap.fromList (concat [distsFor din posin goals | (din, posin):goals <- tails (dirs sz)])
  where distsFor din posin goals = [(dirkey din (posToDir IntMap.! posout), dist) | (dist, posout) <- rights (bfs neigh (`elem` goalposes) [posin])]
          where goalposes = map snd goals
                neigh pos = [pos - sz | pos >= sz && mundwalk ! (pos - sz)] ++ [npos | npos <- [pos - 1, pos + 1], mundwalk ! npos] ++ [pos + sz | pos + sz <= sz * sz && mundwalk ! (pos + sz)]
        posToDir = IntMap.fromList (map swap (dirs sz))

distsRec :: Map Char Room -> Map Char (IntMap [(Dir, Int)]) -> Map Char (IntMap Int) -> Map Char (IntMap Int)
distsRec rooms paths prev = Map.intersectionWith distRec rooms paths
  where distRec (recur, _) = IntMap.map path
          where path segs = sum (zipWith seg segs (drop 1 segs))
                seg (d2, p2) (d1, p1) = prev Map.! (recur ! p1) IntMap.! dirkey d1 (if p1 == p2 then d2 else opposite d2) + if p1 == p2 then 0 else 1

pathsRec :: Int -> Map Char Room -> Map Char (IntMap Int) -> Map Char (IntMap [(Dir, Int)])
pathsRec sz rooms prev = Map.map pathRec rooms
  where pathRec (recur, _) = IntMap.fromList (concat [pathsFor start goals | start:goals <- tails (dirs sz)])
          where pathsFor :: (Dir, Int) -> [(Dir, Int)] -> [(Int, [(Dir, Int)])]
                pathsFor start@(dirin, _) goals = [(dirkey dirin (fst (head path)), path) | (_, path:_) <- astarPathsInt compress neigh (const 0) (`elem` goals) start]
                  where neigh :: (Dir, Int) -> [(Int, (Dir, Int))]
                        neigh (dir, pos) = [(dist + 1, (opposite dirout, npos)) | (dirpair, dist) <- IntMap.assocs outs, dirout <- maybeToList (otherdir dirpair dir), let npos = pos + dpos sz dirout, 0 <= npos && npos < sz * sz] ++ [(dist, (dirout, pos)) | (dirout, posout) <- goals, pos == posout, dist <- maybeToList (IntMap.lookup (dirkey dir dirout) outs)]
                          where outs = prev Map.! (recur ! pos)
        compress (dirin, pos) = pos * 4 + fromEnum dirin

dirs :: Int -> [(Dir, Int)]
dirs sz = [(d, y * sz + x) | (d, y, x) <- [(U, 0, m), (D, sz - 1, m), (L, m, 0), (R, m, sz - 1)]]
  where m = sz `quot` 2

dirkey :: Dir -> Dir -> Int
dirkey a b = bit (fromEnum a) .|. bit (fromEnum b)

otherdir :: Int -> Dir -> Maybe Dir
otherdir k d1 | k `testBit` fromEnum d1 = Just (toEnum (countTrailingZeros (k .&. complement (bit (fromEnum d1)))))
otherdir _ _ = Nothing

opposite :: Dir -> Dir
opposite U = D
opposite D = U
opposite L = R
opposite R = L

dpos :: Int -> Dir -> Int
dpos sz U = -sz
dpos sz D = sz
dpos _ L = -1
dpos _ R = 1

uniform :: Eq b => (a -> b) -> [a] -> b
uniform _ [] = error "empty uniform"
uniform f (x:xs) | any ((/= f x) . f) xs = error "inconsistent uniform"
uniform f (x:_) = f x

trips :: [a] -> [(a, a, a)]
trips [] = []
trips [_] = error "1 trailing element"
trips [_, _] = error "2 trailing elements"
trips (a:b:c:xs) = (a, b, c) : trips xs

room :: ([String], [String], [String]) -> (Char, Room)
room ([['R', 'o', 'o', 'm', ' ', '"', x, '"', ':']], recur, mund) = (x, (listArray b (concat recur), listArray b (map walkable mc)))
  where mc = concat mund
        b = (0, length mc - 1)
room r = error ("bad room " ++ show r)

walkable :: Char -> Bool
walkable '#' = False
walkable '.' = True
walkable c = error (c : " bad char")

main :: IO ()
main = do
  s <- readInputFile
  let ts = trips (splitOn "" (lines s))
      rooms = map room ts
      lens (_, a, b) = length a : length b : map length (a ++ b)
      sz = uniform id (concatMap lens ts)
      d0 = Map.fromList [(name, distMund sz rm) | (name, rm) <- rooms]
      paths = pathsRec sz (Map.fromList rooms) d0
      dists = iterate (distsRec (Map.fromList rooms) paths) d0
  print (dists !! 9 Map.! 'T' IntMap.! dirkey L R)
