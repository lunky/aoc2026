{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
module Day3
  ( day3,
    day3b,
    _input,
    _input2,
    _input3,
    _input4,
    _input5,
    _input6,
    _input7,
    _input8,
    _input9,
    _input10,
    _input11,
  )
where
import Data.List (sort)

day3 :: String -> Int
day3 input = countSquares square $ parseInput input

day3b :: String -> Int
day3b input = countSquares squareb' $ parseInput input

countSquares :: (Num a1, Foldable t) => ((Int, Int) -> [t a2] -> a1) -> [t a2] -> a1
countSquares f grid@(row1 : _) = sum $ [f (x, y) grid | y <- [0 .. ys], x <- [0 .. xs]]
  where
    xs = length grid - 1
    ys = length row1 - 1

tree :: (Int, Int) -> [[Char]] -> Bool
tree xy grid = case getxy xy grid of
  Just '#' -> True
  _ -> False

square :: (Int, Int) -> [[Char]] -> Int
square (x, y) grid =
  length $
    filter
      (== True)
      [tree (x, y) grid && tree (x, y + offset) grid && tree (x + offset, y) grid && tree (x + offset, y + offset) grid | offset <- [1 .. xs]]
  where
    xs = length grid


squareb' :: (Int, Int) -> [[Char]] -> Int
squareb' (x, y) grid = length $ filter (==True) $
     testSquare grid $ [
       [(x, y), (x, y + offset), (x + offset, y), (x + offset, y + offset)] 
       ++ [(x, y), (x, y + offset), (x + offset, y), (x + offset, y + offset)] 
                     | offset <- [1 .. xs]] 
  where
    xs = length grid

squareb'' (x, y) grid =
     -- testSquare grid $ 
     sq 
     -- ++ (map rotateSquare sq)
  where
    xs = length grid
    sq = [sort [(x, y), (x, y - offset), (x + offset, y), (x + offset, y - offset)] 
                     | offset <- [1 .. xs]] 

testSquare grid xs = map and $ map (map (\a-> tree a grid)) xs

getxy :: (Int, Int) -> [[Char]] -> Maybe Char
getxy _ [] = Nothing
getxy (x, y) grid@(row1 : _)
  | x < 0 || x > (maxX - 1) || y < 0 || y > (maxY - 1) = Nothing
  | otherwise = Just $ grid !! y !! x
  where
    maxX = length row1
    maxY = length grid

rotateSquare :: [(Int,Int)] -> [(Int,Int)]
rotateSquare [
  (bottomLx,bottomLy), 
  (topLx,topLy), 
  (bottomRx,bottomRy),
  (topRx, topRy)] =  
              if (topLy <= bottomLy ) then
              [
                (bottomLx+1,bottomLy+1),
                (topLx,topLy), 
                (topRx-1+rise', topRy+1-run'), 
                (topRx-1, topRy+1)
              ] else 
              [
                (bottomLx-1,bottomLy+1),
                (topLx,topLy), 
                (topRx-1+rise, topRy-1-run), 
                (topRx-1, topRy-1) 
              ] 
    where rise = topRy-topLy-1
          run = topRx-topLx-1
          rise' = topRy-topLy+1
          run' = topRx-topLx-1


parseInput :: String -> [String]
parseInput input = lines input

_input :: String
_input = "#...#\n.....\n.....\n.....\n#...#"

_input2 :: String
_input2 = ".#..#\n.....\n.....\n.#..#\n....."

_input3 :: String
_input3 = ".....\n.....\n.##..\n.##..\n....."

_input4 :: String
_input4 = "#.###\n.##.#\n##.##\n.#.#.\n.##.#"

_input5 :: String
_input5 = "#..#\n.##.\n.##.\n#..#"

_input6 :: String
_input6 = "#...#\n.....\n..#.#\n.....\n#.#.#"

_input7 :: String
_input7 = "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#"

_input8 :: String
_input8 = ".##..\n.##.#\n.....\n#.##.\n..##."

_input9 :: String
_input9 = "#.#.#\n.....\n#.#.#\n.....\n#.#.#"

_input10 :: String
_input10 = "#####\n#####\n#####\n#####\n#####"

_input11 :: String
_input11 = ".#...\n....#\n.....\n#....\n...#."
