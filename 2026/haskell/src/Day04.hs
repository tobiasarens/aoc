module Day04 (part1, part2) where
import Parsing (splitByLine)
import Debug.Trace (traceShowId)
import Data.List (find)
import Data.Maybe (fromMaybe)

data Color = R | O | Y | G | B | V | N deriving (Eq)

instance Show Color where
    show N = "?"
    show R = "r"
    show O = "o"
    show Y = "y"
    show G = "g"
    show B = "b"
    show V = "v"
    showList cs rest = concatMap show cs ++ rest

type Barcode = [Color]

part1 :: String -> Int
part1 = sum . map solutions . parseCodes


solutions :: Barcode -> Int
solutions !barcode =   (fromMaybe 0) . find (isSolution barcode) $ [i | i <- [16..(length barcode)]]

isSolution :: Barcode -> Int -> Bool
isSolution bc l = any (\s -> barcodeMatch (take (length bc) (cycle s)) bc) sols
    where
        sols =  getPrefixesOfLength bc l


part2 :: String -> Int
part2 =  solutions . concat . parseCodes



parseCodes :: String -> [Barcode]
parseCodes = map (map parseColor) . splitByLine

parseColor :: Char -> Color
parseColor c
    | c == 'r' = R
    | c == 'o' = O
    | c == 'y' = Y
    | c == 'g' = G
    | c == 'b' = B
    | c == 'v' = V
    | otherwise = N


getPrefixesOfLength :: Barcode -> Int -> [Barcode]
getPrefixesOfLength _ 0 = [[]]
getPrefixesOfLength [] _ = []
getPrefixesOfLength (x:xs) n
    | x /= N = map (x:) (getPrefixesOfLength xs (n-1))
    | otherwise = concat [map (c:) (getPrefixesOfLength xs (n-1)) | c <- [R,O,Y,G,B,V]]


barcodeMatch :: Barcode -> Barcode -> Bool
barcodeMatch (x:xs) (y:ys) = colorMatch x y && barcodeMatch xs ys
barcodeMatch [] [] = True
barcodeMatch _ _ = False

colorMatch :: Color -> Color -> Bool
colorMatch c c'
    | c == N || c' == N = True
    | otherwise = c == c'