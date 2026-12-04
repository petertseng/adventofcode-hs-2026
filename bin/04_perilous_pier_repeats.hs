import AdventOfCode (readInputFile)

import qualified Data.IntMap as IntMap
import Data.List (find)
import Data.Maybe (fromMaybe)

possible :: Eq a => [(Int, a)] -> Int -> Bool
possible s n = possible' IntMap.empty s
  where possible' _ [] = True
        possible' reqs ((i, x):xs) = case IntMap.lookup k reqs of
          Nothing -> possible' (IntMap.insert k x reqs) xs
          Just y -> y == x && possible' reqs xs
          where k = i `rem` n

best :: String -> Int
best s = fromMaybe (length s) (find (possible nonQs) [1 .. length s - 1])
  where nonQs = filter ((/= '?') . snd) (zip [0..] s)

main :: IO ()
main = do
  s <- readInputFile
  print (sum (map best (lines s)))
  print (best (filter (/= '\n') s))
