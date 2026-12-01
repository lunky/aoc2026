module Day1
  ( day1,
    day1b,
    _input,
  )
where

import Data.List (sort, sortOn)
import qualified Data.List.NonEmpty as NE
import Data.Ord (Down (..))

day1 :: String -> Int
day1 input = day1' (Down . length) input

day1b :: String -> Int
day1b input = day1' length input

day1' :: (Ord b) => (NE.NonEmpty Int -> b) -> String -> Int
day1' f input = product $ map NE.head $ take 3 $ sortOn f $ NE.group $ sort $ parseInput input

parseInput :: String -> [Int]
parseInput input = map read $ lines input

_input :: String
_input = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"
