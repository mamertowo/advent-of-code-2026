parseInput :: [String] -> (String, Integer, Integer)
parseInput [seedLine, startLine, lengthLine] = (
        afterSpace seedLine,
        (read . afterSpace . afterSpace) startLine + 100000000000000,
        (read . afterSpace . afterSpace) lengthLine
    )
    where
        afterSpace = drop 1 . dropWhile (/= ' ')

charAt :: String -> Integer -> Char
charAt seed i | i < len seed = seed !! fromInteger i
              | otherwise    = let (s, o) = stepFrom i 1 (len seed)
                               in charAt seed (s-1 + o)
    where
        stepFrom j s p | j >= p && j < p + s = (s, p + s-1 - j)
                       | otherwise           = stepFrom j (s+1) (p+s)
        
        len = toInteger . length

-- Tarda 69 segundos en correr and thats enough for me
-- Se podria acelerar almacenando los intervalos de stepFrom y haciendo 
-- busqueda binaria, pero no gracias
password :: (String, Integer, Integer) -> String
password (seed, start, length) = map (charAt seed) [start-1..start+length-2]

main = interact (show . password . parseInput . lines)
