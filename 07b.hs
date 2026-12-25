import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf, nub, findIndex)

data Dependency = None (Int, Int) 
                | Offset String (Int, Int) 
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

equations :: Map.Map String Dependency -> [(Map.Map Int Float, Float)]
equations m = eqs (Map.assocs m)
    where
        eqs :: [(String, Dependency)] -> [(Map.Map Int Float, Float)]
        eqs [] = []
        eqs ((x, None (i, j)) : es) = 
            let (xi, xj) = toVarNumbers vns x
            in [
                (Map.fromList [(xi, 1)], fi i), 
                (Map.fromList [(xj, 1)], fi j)
            ] ++ eqs es
        -- xi + oi = yi -> yi - xi = oi
        eqs ((x, Offset y (oi, oj)) : es) = 
            let (xi, xj) = toVarNumbers vns x
                (yi, yj) = toVarNumbers vns y
            in [
                (Map.fromList [(yi, 1), (xi, -1)], fi oi), 
                (Map.fromList [(yj, 1), (xj, -1)], fi oj)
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

system :: Int -> [(Map.Map Int Float, Float)] -> ([[Float]], [Float])
system _ []                     = ([], [])
system varAmount ((xs, b) : es) = 
    let (mr, br) = system varAmount es
    in (row xs : mr, b : br)
    where
        row xs = [if Map.member i xs then xs Map.! i else 0 
                    | i <- [0..varAmount-1]]

-- Eliminacion gaussiana, no la quiero implementar
-- (Aparte estoy bastante seguro de que la matriz no es cuadrada)
solve :: [[Float]] -> [Float] -> [Float]
solve m b = undefined

find :: String -> Map.Map String Dependency -> (Float, Float)
find p m = (solution !! pin, solution !! pjn)
    where
        solution = uncurry solve (system (length (varNumbers m)) (equations m))
        (pin, pjn) = toVarNumbers (varNumbers m) p

main = interact (show . (find "X") . parseDependencies . lines)
