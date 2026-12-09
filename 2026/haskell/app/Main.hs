import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06
import qualified Day07
import qualified Day08
import qualified Day09
import qualified Day10
import qualified Day11
import qualified Day12
import System.Environment (getArgs)
import Text.Printf (printf)
import Casting


type Solution = String -> String

solutions :: [(Int, [Solution])]
solutions =
    [ ( 1, [show . Day01.part1, show . Day01.part2])
    , ( 2, [show . Day02.part1, show . Day02.part2])
    , ( 3, [show . Day03.part1, show . Day03.part2])
    , ( 4, [show . Day04.part1, show . Day04.part2])
    , ( 5, [show . Day05.part1, show . Day05.part2])
    , ( 6, [show . Day06.part1, show . Day06.part2])
    , ( 7, [show . Day07.part1, show . Day07.part2])
    , ( 8, [show . Day08.part1, show . Day08.part2])
    , ( 9, [show . Day09.part1, show . Day09.part2])
    , (10, [show . Day10.part1, show . Day10.part2])
    , (11, [show . Day11.part1, show . Day11.part2])
    , (12, [show . Day12.part1, show . Day12.part2])
    ]

main :: IO ()
main = do

    args <- getArgs

    case args of
        [d, p] -> run (readInt d) (readInt p) ""
        [d, p, "s"] -> run (readInt d) (readInt p) "s"
        _ -> putStrLn "usage: aoc26 <day> <part>"


run :: Int -> Int -> String -> IO()
run day part suffix = 
    case lookup day solutions of
        Just sol -> do
            input <- readFile (printf ("input/%02d" ++ suffix ++ ".txt") day)
            putStrLn ((sol !! (part - 1)) input)
        Nothing ->
            putStrLn ("No solution registered for day " ++ show day)
