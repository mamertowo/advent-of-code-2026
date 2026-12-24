import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (find)
import Data.Maybe (fromMaybe)
import Debug.Trace

type Graph = Map.Map Int (Set.Set Int)
type Edge = (Int, Int)

split :: Char -> String -> [String]
split _ ""     = []
split c (s:ss) = takeWhile (/= c) ts : split c (dropWhile (/= c) ts)
    where
        ts = if c == s then ss else (s:ss)

isqrt :: Int -> Int
isqrt = floor . sqrt . fromIntegral

cells :: Graph -> [(Int, Int)]
cells g = [(i, j) | 
                i <- [0..isqrt (length g) - 1], 
                j <- [0..isqrt (length g) - 1]]

edgesInLine :: String -> [Edge]
edgesInLine l = concat [[(v, w), (w, v)] | w <- ws]
    where
        v = read (head (split '-' l))
        ws = map read (((split ',') . head . (drop 1) . (split '-')) l)

addEdgesToGraph :: Graph -> [Edge] -> Graph
addEdgesToGraph g []          = g
addEdgesToGraph g ((v, w):es) = 
    Map.insertWith Set.union v (Set.singleton w)
        (Map.insertWith Set.union w (Set.singleton v) (addEdgesToGraph g es))

parseGraph :: [String] -> Graph
parseGraph []     = Map.empty
parseGraph (l:ls) = addEdgesToGraph (parseGraph ls) (edgesInLine l)

nlist :: Int -> Graph -> [Int]
nlist v g = Set.toList (g Map.! v)

ninterlist :: Int -> Int -> Graph -> [Int]
ninterlist v w g = Set.toList (Set.intersection (g Map.! v) (g Map.! w))

isEdge :: Int -> Graph -> Bool
isEdge v g = length (g Map.! v) <= 3

fixedNodeInCell :: Int -> Int -> Int -> Graph 
                   -> ((Int, Int) -> Int) -> (Int, Int) -> Int
fixedNodeInCell o ou or g f p = nic f p
    where 
        nic _ (0, 0) = o
        nic _ (1, 0) = ou
        nic _ (0, 1) = or
        nic f (i, 0) = fm (find (\c -> isEdge c g && c /= f (i-2, 0)) 
                                (nlist (f (i-1, 0)) g))
        nic f (0, j) = fm (find (\c -> isEdge c g && c /= f (0, j-2)) 
                                (nlist (f (0, j-1)) g))
        nic f (i, j) = fm (find (/= f (i-1, j-1)) 
                                (ninterlist (f (i-1, j)) (f (i, j-1)) g))

        fm = fromMaybe 23000

nodeInCell :: Int -> Int -> Int -> Graph -> (Int, Int) -> Int
nodeInCell o ou or g = nic
    where
        nic p = Map.findWithDefault (fnic nic p) p memo
        fnic = fixedNodeInCell o ou or g

        memo = Map.fromList [(p, fnic nic p) | p <- cells g]

-- Bastante redundante es literalmente la memo pero me da miedo mezclar
cellNode :: Int -> Int -> Int -> Graph -> Map.Map (Int, Int) Int
cellNode o ou or g = Map.fromList [(p, nodeInCell o ou or g p) | p <- cells g]

-- Precondicion: diccionario "inyectivo"
mapFlip :: Ord b => Map.Map a b -> Map.Map b a
mapFlip m = Map.fromList [(v, k) | (k, v) <- Map.assocs m]

nodeCell :: Int -> Int -> Int -> Graph -> Map.Map Int (Int, Int)
nodeCell o ou or = mapFlip . cellNode o ou or

corners :: Graph -> [Int]
corners = Map.keys . (Map.filter ((== 2) . length))

possibleConfigs :: Graph -> [(Int, Int, Int)]
possibleConfigs g = concat [
        [(c, ns !! 0, ns !! 1),
         (c, ns !! 1, ns !! 0)] | 
        c <- corners g, let ns = nlist c g
    ]

shift :: Map.Map Int (Int, Int) -> Int -> (Int, Int) -> (Int, Int)
shift nc n (ei, ej) = let (ni, nj) = nc Map.! n
                      in (ei - ni, ej - nj)

shifted :: Map.Map Int (Int, Int) -> Int -> (Int, Int) -> (Int, Int)
shifted nc n (si, sj) = let (ni, nj) = nc Map.! n
                        in (ni + si, nj + sj)

whereis n g = head [shifted nc 2026 s | 
                        (o, ou, or) <- possibleConfigs g, 
                        let nc = nodeCell o ou or g,
                        let s = shift nc 1 (47, 30),
                        shifted nc 2 s == (29, 59)]

-- Lentisimo porque repito un monton de cosas un monton de veces pero me 
-- importa bastante poco porque funciona y lo sufri bastante
main = interact (show . (whereis 2026) . parseGraph . lines)
