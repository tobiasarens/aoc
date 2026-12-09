module Grid where
import qualified Data.Map as M
import Debug.Trace (trace, traceShowId, traceId, traceWith)
import qualified Data.List as L

type X = Int
type Y = Int
type Coord = (Y, X)

type Grid a = M.Map Coord a

type Row = [Char]

-- Read grid input as a list of rows
fromList :: forall a . Eq a => (Char -> a) -> [Row] -> Grid a
fromList mapping rows = foldr (M.union) M.empty . map (\r -> readRow (fst r) (snd r)) $ zip [1..] rows
    where
        readRow :: Int -> Row -> Grid a
        readRow rowId row = foldr (\e -> M.insert (fst e) (snd e)) M.empty . map (\c -> mapCoord (fst c) rowId (snd c)) $ zip [1..] row

        mapCoord :: Y -> X -> Char -> (Coord, a)
        mapCoord y x c = ((x, y), mapping c)


widthOf :: Grid a -> Int
widthOf = snd . (!! 0) . reverse . L.sort . M.keys


heightOf :: Grid a -> Int
heightOf = fst . (!! 0) . reverse . L.sort . M.keys

dimension :: Grid a -> (Int, Int)
dimension g = (widthOf g, heightOf g)

rowByRow :: Grid a -> [[(Coord, a)]]
rowByRow g = L.groupBy (\a b -> fst (fst a) == fst (fst b)) $ M.toList g


getRow :: Y -> Grid a -> Grid a
getRow y = M.filterWithKey (\k _ -> y == fst k) 

getKeysOf :: Eq a => a -> Grid a -> [Coord]
getKeysOf e = map (fst) . M.toList . M.filter (== e)


render :: forall a . (a -> Char) -> Grid a -> String
render mapping grid = flip (++) ((show . dimension $ grid) ++ "\n\n") . foldl (++) "" . map (++ "\n") . map (renderRow) $ rowByRow grid
    where 
        renderRow :: [(Coord, a)] -> String
        renderRow =  map (mapping . snd)

traceGrid :: (a -> Char) -> Grid a -> Grid a
traceGrid f g = trace (render f g ) g 
