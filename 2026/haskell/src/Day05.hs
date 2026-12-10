{-# OPTIONS_GHC -Wno-type-defaults #-}
module Day05 (part1, part2) where
import Numeric (showOct)
import Data.List (sortBy)
import Debug.Trace
import ListUtil (unique, uniqueOn)
import Control.Monad (replicateM)
import Data.Char (digitToInt)
import qualified Data.Set as Set

data Button = Append Int | Mult Int | Divide Int | Replace Int Int | Oct | Bksp deriving (Eq)

apply :: Int -> Button -> Int
apply 0 (Append x) = x
apply i (Append x) = i * 10 + x
apply i (Mult x) = i * x
apply i (Divide x) = div i x
apply i (Replace r x) = replace i r x
apply i (Oct) = toOct i
apply i Bksp = div i 10

part1 :: String -> Int
part1 _ = sum . traceShowId . map (fst) . traceShowId . sortBy (\a b -> compare (fst a) (fst b)) .getPresses $ part1Permutations buttonsL

part2 :: String -> Int
part2 _ = sum . explore $ buttonsL


getPresses :: [[Button]] -> [(Int, [Button])]
getPresses btns = uniqueOn (\a b -> (fst a == fst b)) [(foldl (apply) 0 combs, combs) | combs <- btns]

buttonsS :: [Button]
buttonsS = [(Append 9), (Mult 9), (Divide 2), (Replace 1 9), (Oct), (Bksp)]

buttonsL :: [Button]
buttonsL = [(Divide 3), (Append 7), Mult 9, Replace 0 1, Append 9, Mult 6, Bksp, Oct, Replace 1 9]


part1Permutations :: [Button] -> [[Button]]
part1Permutations btns = foldl (++) [] [replicateM n btns | n <- [1,2,3]]


replace :: Int -> Int -> Int -> Int
replace number repl replacer = assemble . replace' $ toDigits number
    where
        assemble :: [Int] -> Int
        assemble digits = sum . map (\(idx, d) -> d * (10 ^ idx)) . zip [0..] $ reverse digits
        replace' ::  [Int] -> [Int]
        replace' [] = []
        replace' (x:xs)
            | x == repl = replacer : replace'  xs 
            | otherwise = x : replace'  xs

toOct :: Int -> Int
toOct num = read $ showOct num ""

toDigits :: Int -> [Int]
toDigits = map digitToInt . show 

instance Show Button where
    show (Append x) = "["++show x++"]"
    show (Mult x) = "[*"++show x++"]"
    show (Divide x) = "[/"++show x++"]"
    show (Replace x y) = "["++show x++"->"++show y++"]"
    show (Oct) = "[oct]"
    show (Bksp) = "[bksp]"
    showList cs rest = concatMap show cs ++ "\n" ++ rest


data Dfs = DfsData (Set.Set Int) [Int]

explore :: [Button] -> [Int]
explore btns = ex (DfsData (Set.fromList [0])  [0])
    where
        ex :: Dfs ->[Int]
        ex (DfsData seen []) = Set.toList seen
        ex (DfsData seen (x:xs)) = ex (DfsData seen' xs')
            where
                reached = filter (<=9999) [apply x btn | btn <- btns]
                new = unique . filter (\r -> not (Set.member r seen)) $ reached
                seen' = foldr(Set.insert) seen new
                xs' = xs ++ new