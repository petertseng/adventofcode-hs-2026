import AdventOfCode (readInputFile)

import Data.Containers.ListUtils (nubOrd)
import qualified Data.IntSet as IntSet
import Data.List (tails)

type Pos = (Int, Int)

sq :: (Pos -> Bool) -> (Pos, Int) -> Bool
sq isTree ((y1, x1), y2) = y2 > y1 && all isTree [(y2, x2), (y2, x1), (y1, x2)]
  where x2 = x1 + (y2 - y1)

sqrot :: (Pos -> Bool) -> (Pos, Pos) -> Bool
sqrot isTree ((y1, x1), (y2, x2)) = y2 > y1 && x2 > x1 && all isTree [(y3, x3), (y4, x4)]
  where dy = y2 - y1
        dx = x2 - x1
        y3 = y2 + dx
        x3 = x2 - dy
        y4 = y1 + dx
        x4 = x1 - dy

count :: (a -> Bool) -> [a] -> Int
count f = length . filter f

enumGrid :: [[a]] -> [(Pos, a)]
enumGrid = concat . zipWith enumRow [0..]
  where enumRow y = zipWith (\x cell -> ((y, x), cell)) [0..]

tree :: Char -> Bool
tree '#' = True
tree '.' = False
tree c = error (c : " neither # nor .")

main :: IO ()
main = do
  s <- readInputFile
  let trees = [pos | (pos, c) <- enumGrid (lines s), tree c]
      width = maximum (map snd trees) + 1
      treeSet = IntSet.fromAscList [y * width + x | (y, x) <- trees]
      isTree (y, x) = 0 <= x && x < width && (y * width + x) `IntSet.member` treeSet
      ys = nubOrd (map fst trees)
      aligned = count (sq isTree) [(p, y) | p <- trees, y <- ys]
  print aligned
  print (aligned + count (sqrot isTree) [(p1, p2) | p1:p2s <- tails trees, p2 <- p2s])
