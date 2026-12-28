{- cabal: 
build-depends: base, containers, hmatrix 
-}

import qualified Numeric.LinearAlgebra.Data as HM
import Numeric.LinearAlgebra((<\>))

import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf, nub)

data Dependency = None String (Int, Int) 
                | Offset String String (Int, Int) 
                | Between String String String
    deriving Show

parseDependencies :: [String] -> [Dependency]
parseDependencies = map parseLine
    where
        parseLine l = let location = takeWhile (not . isSpace) l
                          deptext  = drop (length location + 4) l
                      in parseDep location deptext
        parseDep l d | isPrefixOf "at" d      = parseNone l (drop 3 d)
                     | isPrefixOf "between" d = parseBetween l (drop 8 d)
                     | otherwise              = parseOffset l d
        parseNone l s = let i = read (takeWhile (/= ',') s)
                            j = read (drop 1 (dropWhile (/= ',') s))
                        in None l (i, j)
        parseBetween l s = let first  = takeWhile (not . isSpace) s
                               second = drop (length first + 5) s
                           in Between l first second
        parseOffset l s = 
            let sfst = takeWhile (/= ',') s
                ssnd = takeWhile (not . isSpace) (drop (length sfst + 1) s)
                target = drop (length sfst + length ssnd + 7) s
            in Offset l target (parseSigned sfst, parseSigned ssnd)
        parseSigned   ('+' : n) = read n
        parseSigned n@('-' : _) = read n

varNumbers :: [Dependency] -> Map.Map String Int
varNumbers deps = Map.fromList [(vars !! i, i) | i <- [0..length vars - 1]]
    where
        vars = nub (concatMap extractVars deps)

        extractVars (None x _)      = [x ++ "1", x ++ "2"]
        extractVars (Offset x y _)  = [x ++ "1", x ++ "2", y ++ "1", y ++ "2"]
        extractVars (Between x y z) = [x ++ "1", x ++ "2", y ++ "1", y ++ "2", 
                                                           z ++ "1", z ++ "2"]

toVarNumbers :: Map.Map String Int -> String -> (Int, Int)
toVarNumbers vns x = (vns Map.! (x ++ "1"), vns Map.! (x ++ "2"))

-- Quedo horrible esto pero who cares
equations :: Map.Map String Int -> [Dependency] 
          -> [(Map.Map Int Double, Double)]
equations _ [] = []
equations vns (None x (i, j) : es) =
    let (xi, xj) = toVarNumbers vns x
    in [
        (Map.fromList [(xi, 1)], fromIntegral i), 
        (Map.fromList [(xj, 1)], fromIntegral j)
    ] ++ equations vns es
-- yi + oi = xi -> xi - yi = oi
equations vns (Offset x y (oi, oj) : es) = 
    let (xi, xj) = toVarNumbers vns x
        (yi, yj) = toVarNumbers vns y
    in [
        (Map.fromList [(xi, 1), (yi, -1)], fromIntegral oi), 
        (Map.fromList [(xj, 1), (yj, -1)], fromIntegral oj)
    ] ++ equations vns es
-- xi = (yi + zi) / 2 -> yi + zi - 2xi = 0
equations vns (Between x y z : es) =
    let (xi, xj) = toVarNumbers vns x
        (yi, yj) = toVarNumbers vns y
        (zi, zj) = toVarNumbers vns z
    in [
        (Map.fromList [(yi, 1), (zi, 1), (xi, -2)], 0),
        (Map.fromList [(yj, 1), (zj, 1), (xj, -2)], 0)
    ] ++ equations vns es

system :: Int -> [(Map.Map Int Double, Double)] -> ([[Double]], [Double])
system _ []                     = ([], [])
system varAmount ((xs, b) : es) = 
    let (mr, br) = system varAmount es
    in (row xs : mr, b : br)
    where
        row xs = [if Map.member i xs then xs Map.! i else 0 
                    | i <- [0..varAmount-1]]

solve :: [[Double]] -> [Double] -> [Double]
solve m b = HM.toList ((HM.fromLists m) <\> (HM.fromList b))

find :: String -> [Dependency] -> (Int, Int)
find p m = (round (solution !! pin), round (solution !! pjn))
    where
        solution = uncurry solve 
            (system (length (varNumbers m)) (equations (varNumbers m) m))
        (pin, pjn) = toVarNumbers (varNumbers m) p

-- Esto se corre con cabal run en vez de runghc
main = interact (show . (find "X") . parseDependencies . lines)
