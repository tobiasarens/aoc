module Day03 (part1, part2) where
import Grid
import Parsing (splitByLine)
import Vector2 (Vec, rotate90, vec2Add)
import qualified Data.Map as Map

data Cell = T | E deriving (Eq, Show)
type Forest = Grid Cell

part1 :: String -> Int
part1 = (\f -> countSquares (vecsH (dimension f)) f) . parseInput


part2 :: String -> Int
part2 = (\f -> countSquares (vecsAll (dimension f)) f) . parseInput



countSquares :: (Coord -> [Vec]) -> Forest -> Int
countSquares vecs forest = foldl (\acc (_, l) -> acc + (l)) 0  
    . map (\(c, l) -> (c, length l))
    . map (\c -> (c, checkCoord c)) 
    $ Map.keys forest
    where

        checkCoord :: Coord -> [Vec]
        checkCoord coord = filter (isSquare forest coord) $ (vecs coord)


-- Get all possible vectors to check from a coordinate
-- But only horizontal to the end
vecsH :: (Int, Int) -> Coord -> [Vec]
vecsH (width, height) (cy, cx) = [(x, 0) | x <- [1..(min (width - cx) (height - cy))]]

vecsAll :: (Int, Int) -> Coord -> [Vec]
vecsAll (width, height) (cy, cx) = [(x, y) | x <- [1..(min (width - cx) (height - cy))], y <- [0..height]]


isSquare :: Forest -> Coord -> Vec -> Bool
isSquare f c v = all (isTree) . map (addVecToCoord c) $ corners v
    where
        isTree :: Coord -> Bool
        isTree cell = Map.lookup cell f == Just T

addVecToCoord :: Coord -> Vec -> Coord
addVecToCoord (cy, cx) (x, y) = (cy + y, cx + x)

corners :: Vec -> [Vec]
corners v = [(0,0), v, v', vec2Add v  v']
    where
        v' = rotate90 v

parseInput :: String -> Forest
parseInput inp = traceGrid showCell . Grid.fromList parseCell $ splitByLine inp


parseCell :: Char -> Cell
parseCell x
    | x == '#' = T
    | otherwise = E

showCell :: Cell -> Char
showCell T = '#'
showCell E = '.'