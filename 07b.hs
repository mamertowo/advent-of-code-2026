{- cabal: 
build-depends: base, containers, linearEqSolver 
-}

import Math.LinearEquationSolver(Solver(Z3), solveRationalLinearEqs)

import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf, nub, findIndex)
import Data.Maybe(fromMaybe)

data Dependency = None (Rational, Rational) 
                | Offset String (Rational, Rational) 
                | Between String String

parseDependencies :: [String] -> Map.Map String Dependency
parseDependencies = Map.fromList . map parseLine
    where
        parseLine l = let location = takeWhile (not . isSpace) l
                          deptext  = drop (length location + 4) l
                      in (location, parseDep deptext)
        parseDep d | isPrefixOf "at" d      = parseNone (drop 3 d)
                   | isPrefixOf "between" d = parseBetween (drop 8 d)
                   | otherwise              = parseOffset d
        parseNone s = let i = toRational (read (takeWhile (/= ',') s))
                          j = toRational (read (drop 1 (dropWhile (/= ',') s)))
                      in None (i, j)
        parseBetween s = let first  = takeWhile (not . isSpace) s
                             second = drop (length first + 5) s
                         in Between first second
        parseOffset s = 
            let sfst = takeWhile (/= ',') s
                ssnd = takeWhile (not . isSpace) (drop (length sfst + 1) s)
                target = drop (length sfst + length ssnd + 7) s
            in Offset target (parseSigned sfst, parseSigned ssnd)
        parseSigned   ('+' : n) = toRational (read n)
        parseSigned n@('-' : _) = toRational (read n)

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

equations :: Map.Map String Dependency -> [(Map.Map Int Rational, Rational)]
equations m = eqs (Map.assocs m)
    where
        eqs :: [(String, Dependency)] -> [(Map.Map Int Rational, Rational)]
        eqs [] = []
        eqs ((x, None (i, j)) : es) = 
            let (xi, xj) = toVarNumbers vns x
            in [
                (Map.fromList [(xi, 1)], i), 
                (Map.fromList [(xj, 1)], j)
            ] ++ eqs es
        -- yi + oi = xi -> xi - yi = oi
        eqs ((x, Offset y (oi, oj)) : es) = 
            let (xi, xj) = toVarNumbers vns x
                (yi, yj) = toVarNumbers vns y
            in [
                (Map.fromList [(xi, 1), (yi, -1)], oi), 
                (Map.fromList [(xj, 1), (yj, -1)], oj)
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

system :: Int -> [(Map.Map Int Rational, Rational)] 
              -> ([[Rational]], [Rational])
system _ []                     = ([], [])
system varAmount ((xs, b) : es) = 
    let (mr, br) = system varAmount es
    in (row xs : mr, b : br)
    where
        row xs = [if Map.member i xs then xs Map.! i else 0 
                    | i <- [0..varAmount-1]]

solve :: [[Rational]] -> [Rational] -> IO (Maybe [Rational])
solve = solveRationalLinearEqs Z3

find :: String -> Map.Map String Dependency -> IO (Rational, Rational)
find p d =
    do let (pin, pjn) = toVarNumbers (varNumbers d) p
       solution <- uncurry solve (system (length (varNumbers d)) (equations d))
       return $ case solution of 
                     Nothing -> (-23, -23)
                     Just s  -> (s !! pin, s !! pjn)

main = do rawInput <- getContents
          solution <- find "X" (parseDependencies (lines rawInput))
          putStrLn (show solution)
