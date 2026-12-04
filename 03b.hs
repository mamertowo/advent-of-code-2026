isSquare :: [String] -> (Int, Int) -> Int -> Int -> Bool
isSquare grid (i, j) o r = 
    grid !! i !! (j + r) == '#' &&
    grid !! (i + r) !! (j + o) == '#' &&
    grid !! (i + (o - r)) !! j == '#' &&
    grid !! (i + o) !! (j + (o - r)) == '#'

-- Advent of Code, no Advent of Speed
squares :: [String] -> Int
squares grid@(g:gs) = length [
        ((i, j), o, r) |
        i <- [0..length grid - 1], j <- [0..length g - 1], 
        o <- [1..min (length grid - 1 - i) (length g - 1 - j)],
        r <- [0..o-1],
        isSquare grid (i, j) o r
    ]

main = interact (show . squares . lines)
