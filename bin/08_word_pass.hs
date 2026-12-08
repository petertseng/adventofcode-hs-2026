import AdventOfCode (readInputFile)

import Data.Foldable (for_)

pw :: String -> Int -> Char
pw seed i = if i < length seed then seed !! i else pw seed (triangle - 1 + fromTriangleEnd)
  where fromSeedEnd = i - length seed + 1
        triangle = tri fromSeedEnd
        triangleEnd = triangle * (triangle + 1) `quot` 2
        fromTriangleEnd = triangleEnd - fromSeedEnd

tri :: Int -> Int
tri n | v * (v + 1) `quot` 2 < n = error "too small"
      | v * (v - 1) `quot` 2 >= n = error "too big"
      | otherwise = v
  where v = ceiling d
        d = (sqrt (8 * fromIntegral n + 1) - 1) / 2 :: Double

main :: IO ()
main = do
  s <- readInputFile
  let params = map words (lines s)
      (seed, start, len) = case params of
        [["Seed:", sd], ["Password", "start:", st], ["Password", "length:", ln]] -> (sd, read st - 1, read ln)
        _ -> error ("bad params " ++ show params)
      is = take len [start..]
  for_ [0, 100000000000000] $ \base ->
    putStrLn (map (pw seed . (+ base)) is)
