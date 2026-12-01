{-# LANGUAGE TupleSections #-}

import AdventOfCode (readInputFile)

import Data.Foldable (for_)
import Data.Function (on)
import qualified Data.IntMap as IntMap
import Data.List (foldl', sortBy)

freq :: [Int] -> [(Int, Int)]
freq = IntMap.assocs . IntMap.fromListWith (+) . map (, 1)

main :: IO ()
main = do
  s <- readInputFile
  let freqs = freq (map read (lines s))
  for_ [flip compare, compare] $ \f ->
      let best3 = take 3 (sortBy (f `on` snd) freqs) in
      print (foldl' (*) 1 (map fst best3))
