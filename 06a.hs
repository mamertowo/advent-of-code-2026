import qualified Data.Map as Map
import qualified Data.Set as Set
import Debug.Trace

split :: Char -> String -> [String]
split _ ""     = []
split c (s:ss) = takeWhile (/= c) ts : split c (dropWhile (/= c) ts)
    where
        ts = if c == s then ss else (s:ss)

edgesInLine :: String -> [(Int, Int)]
edgesInLine l = concat [[(v, w), (w, v)] | w <- ws]
    where
        v = read (head (split '-' l))
        ws = map read (((split ',') . head . (drop 1) . (split '-')) l)

addEdgesToGraph :: Map.Map Int (Set.Set Int) -> [(Int, Int)] -> Map.Map Int (Set.Set Int)
addEdgesToGraph g []          = g
addEdgesToGraph g ((v, w):es) = 
    Map.insertWith Set.union v (Set.singleton w)
        (Map.insertWith Set.union w (Set.singleton v) (addEdgesToGraph g es))

parseGraph :: [String] -> Map.Map Int (Set.Set Int)
parseGraph []     = Map.empty
parseGraph (l:ls) = addEdgesToGraph (parseGraph ls) (edgesInLine l)

maxDistance :: Map.Map Int (Set.Set Int) -> Set.Set Int -> [(Int, Int)] -> Int
maxDistance _ _ []             = 0
maxDistance g seen ((v, d):qs) | Set.member v seen = maxDistance g seen qs
                               | otherwise         = max d (maxDistance g 
                                                        (Set.insert v seen) 
                                                        (qs ++ (map (,d+1) (Set.toList (g Map.! v)))))

center :: Map.Map Int (Set.Set Int) -> Int
center g = (snd . minimum) (map (\v -> (maxDistance g Set.empty [(v, 0)], v)) (Map.keys g))

main = interact (show . center . parseGraph . lines)
