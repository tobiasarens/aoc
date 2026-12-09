module Day01 (part1, part2) where
import Parsing (splitByLine)
import Casting (readInt)
import Debug.Trace ( traceShowId)
import ListUtil (countOccurrences)

part1 :: String -> Int
part1 inp = foldr (*) 1 . map (fst) . top3 $ parseInput inp

parseInput :: String -> [Int]
parseInput = map (readInt) . splitByLine

top3 :: [Int] -> [(Int, Int)]
top3 list = take 3 . reverse $ countOccurrences list


last3 :: [Int] -> [(Int, Int)]
last3 list = take 3 $ countOccurrences list


part2 :: String -> Int
part2 inp = foldr (*) 1 . map (fst) . last3 $ parseInput inp
