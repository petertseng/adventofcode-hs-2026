import AdventOfCode (readInputFile)
import AdventOfCode.Search (bfs)

import Data.Either (rights)
import Numeric (showOct)

oct :: Int -> Int
oct v = read (showOct v "")

replace :: Char -> Char -> Int -> Int
replace from to v = read (map repl (show v))
  where repl x = if x == from then to else x

func :: String -> Int -> Int
func ('*':a) = (* read a)
func ('/':a) = (`quot` read a)
func (a:'-':'>':b:"") = replace a b
func "oct" = oct
func "bksp" = (`quot` 10)
func a = (+ read a) . (* 10)

button :: String -> String
button ('[':s@(_:_)) = if last s == ']' then init s else error (s ++ "didn't end in ]")
button s = error (s ++ " not a button")

main :: IO ()
main = do
  s <- readInputFile
  let fs = map (func . button) (words s)
      neigh v = filter (<= 9999) (map ($ v) fs)
      answers = rights (bfs neigh (const True) [0])
  print (sum (map snd (takeWhile ((<= 3) . fst) answers)))
  print (sum (map snd answers))
