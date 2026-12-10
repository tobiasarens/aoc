module ListUtil where
import Data.List (sortBy, find)
import Debug.Trace


count :: Eq a => a -> [a] -> Int
count _ [] = 0
count c (x:xs)
    | x == c = 1 + count c xs
    | otherwise = count c xs

member :: Eq a => a -> [a] -> Bool
member _ [] = False
member c (x:xs) 
    | c == x = True
    | otherwise = member c xs

unique :: Eq a => [a] -> [a]
unique = unique' []
    where
        unique' seen [] = seen
        unique' seen (x:xs) 
            | member x seen = unique' seen xs
            | otherwise = unique' (x:seen) xs


uniqueOn :: forall a . (a -> a -> Bool) -> [a] -> [a]
uniqueOn fn = unique' []
    where
        unique' seen [] = seen
        unique' seen (x:xs) = case (find (fn x) seen) of
            Just _ -> unique' seen xs
            Nothing -> unique' (x:seen) xs

countOccurrences :: Eq a => [a] -> [(a, Int)]
countOccurrences [] = []
countOccurrences list = sortBy (\x y -> compare (snd x) (snd y)). map (\x -> (x, count x list)) $ unique list


flatten :: [[a]] -> [a]
flatten [] = []
flatten [[]] = []
flatten (x:xs) = foldr (:) [] x ++ flatten xs

findAll :: (a -> Bool) -> [a] -> [a]
findAll _ [] = []
findAll f (x:xs) 
    | f x = x : findAll f xs
    | otherwise = findAll f xs


traceLength :: [a] -> [a]
traceLength l = do
    let !_ = traceShowId $ length l
    l
