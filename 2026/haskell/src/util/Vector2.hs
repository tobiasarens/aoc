
module Vector2 where

type Vec = (Int, Int) 

-- Rotates 90 clockwise
rotate90 :: Vec -> Vec
rotate90 (x, y) = (-y, x)

manhatten :: Vec -> Int
manhatten (x, y) = (x * x) + (y * y)

vec2Add :: Vec -> Vec -> Vec
vec2Add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2) 