module Day2
  ( day2,
    day2b,
    _input,
    _input2,
  )
where

import Data.List (nub, permutations)

idx :: (Num a) => Char -> a
idx 'r' = 0
idx 'o' = 1
idx 'y' = 2
idx 'g' = 3
idx 'b' = 4
idx 'v' = 5
idx _ = error "invalid input"

day2 :: String -> Int
day2 input = sum $ zipWith dist ('r' : input) input

dist :: Char -> Char -> Int
dist start end = 1 + (idx end - idx start - 1) `mod` 6

day2b :: String -> Int
day2b input =
  maximum (map day2 $ permutations colors)
    + ((length input - length colors) * 6)
  where
    colors = nub input

_input :: String
_input = "obbvb"

_input2 :: String
_input2 = "rybryb"
