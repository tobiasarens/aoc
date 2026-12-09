module Parsing where


splitByLine :: String -> [String]
splitByLine inp = reverse . map reverse $ splitBuffer inp []
    where
        splitBuffer :: [Char] -> [Char] -> [String]
        splitBuffer [] _ = []
        splitBuffer (x:xs) buf 
            | xs == [] = [x:buf]
            | x == '\n' = (splitBuffer xs []) ++ [buf]
            | otherwise = splitBuffer xs (x:buf)
