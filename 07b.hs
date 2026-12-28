import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf, nub, findIndex)

data Dependency = None (Rational, Rational) 
                | Offset String (Rational, Rational) 
                | Between String String

data Variable = I String | J String
    deriving (Eq, Ord, Show)

type Term = (Variable, Rational) -- Variable * Coeficiente

type Equation = ([Term], Rational) -- Term + Term + ... = Termino independiente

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

equations :: Map.Map String Dependency -> [Equation]
equations m = eqs (Map.assocs m)
    where
        eqs :: [(String, Dependency)] -> [Equation]
        eqs [] = []
        -- x = p
        eqs ((x, None (i, j)) : es) = 
            [([(I x, 1)], i), ([(J x, 1)], j)] ++ eqs es
        -- y + o = x -> x - y = o
        eqs ((x, Offset y (oi, oj)) : es) = [
                ([(I x, 1), (I y, -1)], oi),
                ([(J x, 1), (J y, -1)], oj)
            ] ++ eqs es
        -- x = (y + z)/2 -> y + z - 2x = 0
        eqs ((x, Between y z) : es) = [
                ([(I y, 1), (I z, 1), (I x, -2)], 0),
                ([(J y, 1), (J z, 1), (J x, -2)], 0)
            ] ++ eqs es

simplify :: Map.Map Variable Rational -> [Equation] -> [Equation]
simplify value eqs = map simplifyEq eqs
    where
        simplifyEq ([], ti)          = ([], ti)
        simplifyEq (((v, c):ts), ti) 
            | Map.member v value = (rts, rti - (c * value Map.! v))
            | otherwise          = ((v, c) : rts, rti)
            where 
                (rts, rti) = simplifyEq (ts, ti)

eval :: Map.Map Variable Rational -> [Equation] 
      -> (Map.Map Variable Rational, [Equation])
eval value []            = (value, [])
eval value ((ts, ti):es) = case ts of 
    [(v, c)] -> (Map.insert v (ti / c) rvals, reqs)
    _        -> (rvals, (ts, ti):reqs)
    where
        (rvals, reqs) = eval value es

-- Consiste en rezar que la convergencia incluya a X
-- Spoilers: No fue el caso :(
solve :: Map.Map Variable Rational -> [Equation]
      -> (Map.Map Variable Rational, [Equation])
solve value eqs | nvals == value && eqs == neqs = (value, eqs)
                | otherwise                     = solve nvals neqs
    where
        (nvals, neqs) = (evals, simplify evals eeqs)
        (evals, eeqs) = eval value eqs 

find :: String -> Map.Map String Dependency -> (Rational, Rational)
find v deps | found     = (solved Map.! I v, solved Map.! J v)
            | otherwise = (800815, 800815)
    where
        found = Map.member (I v) solved && Map.member (J v) solved
        (solved, _) = solve Map.empty (equations deps)

-- main = interact (show . snd . (solve Map.empty) . equations . parseDependencies . lines)
main = interact (show . (find "X") . parseDependencies . lines)
