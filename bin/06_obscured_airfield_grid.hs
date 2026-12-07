import AdventOfCode (readInputFile)
import AdventOfCode.Split (splitOn, splitOnOne)

import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.List ((\\), delete, minimumBy, zipWith4)
import Data.Ord (comparing)
import Data.Tuple (swap)

type Pos = (Int, Int)

mktop :: IntMap [Int] -> Int -> Int -> [Int]
mktop neigh left toAdd = toAdd : mktop neigh toAdd toAdd'
  where cand = delete left (neigh IntMap.! toAdd)
        toAdd' = minimumBy (comparing (length . (neigh IntMap.!))) cand

mkrows :: IntMap [Int] -> [Int] -> [Int] -> [[Int]]
mkrows neigh uu u = new : mkrows neigh u new
  where new = zipWith4 (mkrow neigh) uu (-1 : u) u (drop 1 u ++ [-1])

mkrow :: IntMap [Int] -> Int -> Int -> Int -> Int -> Int
mkrow neigh uu ul u ur = case (neigh IntMap.! u) \\ [uu, ul, ur] of
  [x] -> x
  l -> error ("bad mkrow " ++ show l)

vmap :: (Int -> Int) -> Pos -> Pos
vmap f (y, x) = (f y, f x)

vzip :: (Int -> Int -> Int) -> Pos -> Pos -> Pos
vzip f (y1, x1) (y2, x2) = (f y1 y2, f x1 x2)

vminus :: Pos -> Pos -> Pos
vminus = vzip (-)

vmult :: Pos -> Pos -> Pos
vmult = vzip (*)

isqrt :: Int -> Int
isqrt = dfloor . sqrt . fromIntegral
  where dfloor :: Double -> Int
        dfloor = floor

enumGrid :: [[a]] -> [(Pos, a)]
enumGrid = concat . zipWith enumRow [0..]
  where enumRow y = zipWith (\x cell -> ((y, x), cell)) [0..]

light :: String -> [(Int, [Int])]
light s = (l, rs) : [(r, [l]) | r <- rs]
  where (ls, rss) = splitOnOne '-' s
        l = read ls
        rs = map read (splitOn ',' rss)

main :: IO ()
main = do
  s <- readInputFile
  let neigh = IntMap.fromListWith (++) (concatMap light (lines s))
      sidelen = isqrt (IntMap.size neigh)
      corner = head (IntMap.keys (IntMap.filter ((== 2) . length) neigh))
      topRow = corner : take (sidelen - 1) (mktop neigh corner (head (neigh IntMap.! corner)))
      grid = topRow : take (sidelen - 1) (mkrows neigh (repeat (-1)) topRow)
      centre = grid !! (sidelen `quot` 2) !! (sidelen `quot` 2)
  print centre
  let sample = IntMap.size neigh == 9 && centre == 6
      goal = if sample then 7 else 2026
      poses = IntMap.fromList [(i, pos) | (pos, i) <- enumGrid grid, i `elem` [1, 2, 3, goal]]
      v12 = (poses IntMap.! 1) `vminus` (poses IntMap.! 2)
      expected = if sample then (1, -2) else (18, -29)
      swapOrNot | vmap abs expected == vmap abs v12 = id
                | vmap abs expected == swap (vmap abs v12) = swap
                | otherwise = error ("bad v12 " ++ show v12)
      posOrNeg a b | a == b = 1
                   | a == -b = -1
                   | otherwise = error ("bad " ++ show (a, b))
      mult = vzip posOrNeg (swapOrNot expected) v12
      transform = swapOrNot . vmult mult
      v13 = transform ((poses IntMap.! 1) `vminus` (poses IntMap.! 3))
      v1g = transform ((poses IntMap.! 1) `vminus` (poses IntMap.! goal))
      (gy, gx) = (if sample then (11, 20) else (47, 30)) `vminus` v1g
  if v13 == if sample then (-1, 0) else (-9, -5) then putStrLn (show gy ++ ',' : show gx) else error ("bad v13 " ++ show v13)
