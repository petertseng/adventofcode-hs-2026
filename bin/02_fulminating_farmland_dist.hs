{-# LANGUAGE TupleSections #-}

import AdventOfCode (readInputFile)

import Data.Array ((!), Array, Ix, accumArray, array)
import Data.List (dropWhileEnd)

colours :: String
colours = "roygbv"

nColours :: Int
nColours = length colours

dist :: Int -> Int -> Int
dist a b = b - a + (if b <= a then nColours else 0)

idx :: Array Char Int
idx = array ('a', 'z') (zip colours [1..])

freqArr :: (Ix i) => (i, i) -> [i] -> Array i Int
freqArr bounds xs = accumArray (+) 0 bounds (map (, 1) xs)

main :: IO ()
main = do
  s <- readInputFile
  let idxs = map (idx !) (dropWhileEnd (== '\n') s)
  print (sum (zipWith dist (1 : idxs) idxs))
  let freq = freqArr (1, nColours) idxs
      order = filter ((/= 0) . (freq !)) (1 : [nColours, nColours - 1 .. 2])
      dist2 a b = dist a b + (freq ! b - 1) * nColours
  print (sum (zipWith dist2 (1 : order) order))
