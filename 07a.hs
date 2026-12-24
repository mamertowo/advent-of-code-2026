import qualified Data.Map as Map
import Data.Char(isSpace)
import Data.List(isPrefixOf)

addPairs :: (Int, Int) -> (Int, Int) -> (Int, Int)
addPairs (i1, j1) (i2, j2) = (i1 + i2, j1 + j2)

middlePoint :: (Int, Int) -> (Int, Int) -> (Int, Int)
middlePoint (i1, j1) (i2, j2) = ((i1 + i2) `div` 2, (j1 + j2) `div` 2)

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

find :: String -> Map.Map String Dependency -> (Int, Int)
find p deps = case deps Map.! p of
    None coords     -> coords
    Offset q offset -> addPairs (find q deps) offset
    Between q r     -> middlePoint (find q deps) (find r deps)

main = interact (show . (find "SHOVEL") . parseDependencies . lines)
