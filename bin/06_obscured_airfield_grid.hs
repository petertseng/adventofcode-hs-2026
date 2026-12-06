import AdventOfCode (readInputFile)
import AdventOfCode.Search (bfs)
import AdventOfCode.Split (splitOn, splitOnOne)

import Data.Either (rights)
import Data.Foldable (for_)
import qualified Data.IntMap as IntMap
import Data.Tuple (swap)

leftCorners :: [(Int, Int)] -> (Int, Int)
leftCorners [(17, ll), (31, ul), (49, _lr), (63, _ur)] = (ll, ul)
leftCorners cs = error ("bad " ++ show cs)

light :: String -> [(Int, [Int])]
light s = (l, rs) : [(r, [l]) | r <- rs]
  where (ls, rss) = splitOnOne '-' s
        l = read ls
        rs = map read (splitOn ',' rss)

main :: IO ()
main = do
  s <- readInputFile
  let neigh = IntMap.fromListWith (++) (concatMap light (lines s))
      dists goal = rights . bfs (neigh IntMap.!) goal
      edges = IntMap.keys (IntMap.filter ((< 4) . length) neigh)
      answers = dists (const True) edges
      centre = snd (last answers)
  print centre
  let sample = IntMap.size neigh == 9 && centre == 6
      corners = IntMap.keys (IntMap.filter ((== 2) . length) neigh)
      (ll, ul) = leftCorners (dists (`elem` corners) [1])
      yr = if sample then [10 .. 12] else [20 .. 60]
      xr = if sample then [20 .. 22] else [26 .. 66]
      dist1 = [d | (d, i) <- answers, i == 1]
      distsToMatch | sample = [(1, (11, 20)), (2, (10, 22)), (3, (12, 20))]
                   | dist1 == [4] = [(ll, (60, 26)), (ul, (20, 26))]
                   | otherwise = error ("bad dist1 " ++ show dist1)
      idsToMatch = map fst distsToMatch
      distMap = IntMap.fromList (map swap (dists (`elem` idsToMatch) [if sample then 7 else 2026]))
      mandist (y1, x1) (y2, x2) = abs (y1 - y2) + abs (x1 - x2)
      candidates = [(y, x) | y <- yr, x <- xr, all (\(i, k) -> distMap IntMap.! i == mandist k (y, x)) distsToMatch]
  for_ candidates (\(y, x) -> putStrLn (show y ++ ',' : show x))
