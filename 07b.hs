{- cabal: 
build-depends: base, containers, hmatrix 
-}

import qualified Numeric.LinearAlgebra.Data as HM
import Numeric.LinearAlgebra((<\>))

import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf, nub)

data Dependency = None (Int, Int) 
                | Offset String (Int, Int) 
                | Between String String
    deriving Show

parseDependencies :: [String] -> Map.Map String Dependency
parseDependencies = Map.fromList . map parseLine
    where
        parseLine l = let location = takeWhile (not . isSpace) l
                          deptext  = drop (length location + 4) l
                      in (location, parseDep deptext)
        parseDep d | isPrefixOf "at" d      = parseNone (drop 3 d)
                   | isPrefixOf "between" d = parseBetween (drop 8 d)
                   | otherwise              = parseOffset d
        parseNone s = let i = read (takeWhile (/= ',') s)
                          j = read (drop 1 (dropWhile (/= ',') s))
                      in None (i, j)
        parseBetween s = let first  = takeWhile (not . isSpace) s
                             second = drop (length first + 5) s
                         in Between first second
        parseOffset s = 
            let sfst = takeWhile (/= ',') s
                ssnd = takeWhile (not . isSpace) (drop (length sfst + 1) s)
                target = drop (length sfst + length ssnd + 7) s
            in Offset target (parseSigned sfst, parseSigned ssnd)
        parseSigned   ('+' : n) = read n
        parseSigned n@('-' : _) = read n

varNumbers :: Map.Map String Dependency -> Map.Map String Int
varNumbers m = Map.fromList [(vars !! i, i) | i <- [0..length vars - 1]]
    where
        vars = nub (concatMap extractVars (Map.assocs m))

        extractVars (x, None _)      = [x ++ "1", x ++ "2"]
        extractVars (x, Offset y _)  = [x ++ "1", x ++ "2", y ++ "1", y ++ "2"]
        extractVars (x, Between y z) = [x ++ "1", x ++ "2", y ++ "1", y ++ "2", 
                                                            z ++ "1", z ++ "2"]

toVarNumbers :: Map.Map String Int -> String -> (Int, Int)
toVarNumbers vns x = (vns Map.! (x ++ "1"), vns Map.! (x ++ "2"))

equations :: Map.Map String Dependency -> [(Map.Map Int Double, Double)]
equations m = eqs (Map.assocs m)
    where
        eqs :: [(String, Dependency)] -> [(Map.Map Int Double, Double)]
        eqs [] = []
        eqs ((x, None (i, j)) : es) = 
            let (xi, xj) = toVarNumbers vns x
            in [
                (Map.fromList [(xi, 1)], fi i), 
                (Map.fromList [(xj, 1)], fi j)
            ] ++ eqs es
        -- yi + oi = xi -> xi - yi = oi
        eqs ((x, Offset y (oi, oj)) : es) = 
            let (xi, xj) = toVarNumbers vns x
                (yi, yj) = toVarNumbers vns y
            in [
                (Map.fromList [(xi, 1), (yi, -1)], fi oi), 
                (Map.fromList [(xj, 1), (yj, -1)], fi oj)
            ] ++ eqs es
        -- xi = (yi + zi) / 2 -> yi + zi - 2xi = 0
        eqs ((x, Between y z) : es) =
            let (xi, xj) = toVarNumbers vns x
                (yi, yj) = toVarNumbers vns y
                (zi, zj) = toVarNumbers vns z
            in [
                (Map.fromList [(yi, 1), (zi, 1), (xi, -2)], 0),
                (Map.fromList [(yj, 1), (zj, 1), (xj, -2)], 0)
            ] ++ eqs es

        vns = varNumbers m
        fi = fromIntegral

system :: Int -> [(Map.Map Int Double, Double)] -> ([[Double]], [Double])
system _ []                     = ([], [])
system varAmount ((xs, b) : es) = 
    let (mr, br) = system varAmount es
    in (row xs : mr, b : br)
    where
        row xs = [if Map.member i xs then xs Map.! i else 0 
                    | i <- [0..varAmount-1]]

-- Eliminacion gaussiana, no la quiero implementar
-- (Aparte estoy bastante seguro de que la matriz no es cuadrada)
solve :: [[Double]] -> [Double] -> [Double]
solve m b = HM.toList ((HM.fromLists m) <\> (HM.fromList b))

find :: String -> Map.Map String Dependency -> (Double, Double)
find p m = (solution !! pin, solution !! pjn)
    where
        solution = uncurry solve (system (length (varNumbers m)) (equations m))
        (pin, pjn) = toVarNumbers (varNumbers m) p

showSystem deps = show (HM.fromLists a) ++ "\n" ++ show (HM.fromList b)
    where
        (a, b) = system (length (varNumbers deps)) (equations deps)

showSolution deps = 
    show (uncurry solve (system (length (varNumbers deps)) (equations deps)))

main = interact (showSolution . parseDependencies . lines)
-- main = interact (show . (find "X") . parseDependencies . lines)
