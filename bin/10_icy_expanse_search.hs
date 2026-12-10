import AdventOfCode (readInputFile)
import AdventOfCode.Search (astarInt, bfs)
import AdventOfCode.Split (splitOn)

import Data.Array.IArray ((!), Array, array)
import Data.Either (rights)
import Data.Foldable (for_)
import Data.List (foldl')
import Data.Maybe (fromJust)
import Data.Tuple (swap)

type Region = (Int, Int, [Int], [Int], Int -> Bool, Int -> Int)

dist1 :: Region -> Int
dist1 (_, _, robots, _, _, distFromEnd) = sum (map distFromEnd robots)

-- caution: compress may collide if int is 32 bits.
-- one region has size 25 per robot with 12 robots, which takes 56 bits to store.
dist2 :: Region -> Int
dist2 (width, size, robots, shelters, walkable, distFromEnd) = fst (fromJust (astarInt compress neigh (maximum . map distFromEnd) (== shelters) robots))
  where neigh robos = [(1, moveAll dpos robos) | dpos <- [-width, -1, 1, width]]
        -- we must use robots' local position to avoid collision.
        -- a colliding pair observed in the wild if we don't:
        -- [147, 228, 90, 388, 394, 325, 406, 120, 418, 349, 137, 213] != [147, 228, 90, 388, 394, 325, 406, 120, 418, 349, 134, 288]
        compress = foldl' (\acc pos -> acc * size + local pos) 0
        local pos = (y - 1) * widthPerBot + x `rem` (widthPerBot + 1) - 1
          where (y, x) = pos `quotRem` width
        widthPerBot = (width - 1 - length robots) `quot` length robots
        moveAll dpos = map (move1 dpos)
        move1 dpos pos = let npos = pos + dpos in if walkable npos then npos else pos

region :: [String] -> Region
region s = (width, sizePerRobot, robots, shelters, (walkable !), (distFromEnd !))
  where g = enumGridFlat s
        width = uniform length s
        height = length s
        sizePerRobot = (height - 2) * (width - 1 - length robots) `quot` length robots
        robots = [p | (p, c) <- g, c == '@']
        shelters = [p | (p, c) <- g, c == 'S']
        walkable = array (0, length g - 1) [(p, c `elem` "@.S") | (p, c) <- g] :: Array Int Bool
        neigh = filter (walkable !) . adj4 width
        distFromEnd = array (0, length g - 1) (map swap (rights (bfs neigh (const True) shelters))) :: Array Int Int

adj4 :: Int -> Int -> [Int]
adj4 width pos = [pos - width, pos - 1, pos + 1, pos + width]

uniform :: Eq b => (a -> b) -> [a] -> b
uniform _ [] = error "empty uniform"
uniform f (x:xs) | any ((/= f x) . f) xs = error "inconsistent uniform"
uniform f (x:_) = f x

enumGridFlat :: [[a]] -> [(Int, a)]
enumGridFlat = concat . zipWith enumRow [0..]
  where enumRow y xs = let w = length xs in zipWith (\x cell -> (y * w + x, cell)) [0..] xs

main :: IO ()
main = do
  s <- readInputFile
  let regions = map region (splitOn "" (lines s))
  -- check that astarInt compress won't overflow
  -- print (map (\(width, sz, robos, _, _, _) -> (width, sz, length robos, sz ^ length robos)) regions)
  for_ [dist1, dist2] $ \f -> print (foldl' (*) 1 (map f regions))
