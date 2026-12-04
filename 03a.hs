-- Yo cuando no se lo que es un cuadrado
-- squares :: [String] -> Int
-- squares grid@(g:gs) = length [
--         ((i1, j1), (i2, j2)) | 
--         i1 <- is, i2 <- is, j1 <- js, j2 <- js,
--         i1 < i2, j1 < j2,
--         grid !! i1 !! j1 == '#',
--         grid !! i1 !! j2 == '#',
--         grid !! i2 !! j1 == '#',
--         grid !! i2 !! j2 == '#'
--     ]
--     where 
--         is = [0..length grid - 1]
--         js = [0..length g - 1]

squares :: [String] -> Int
squares grid@(g:gs) = length [
        ((i, j), (i + o, j + o)) |
        i <- [0..length grid - 1], j <- [0..length g - 1], 
        grid !! i !! j == '#',
        o <- [1..min (length grid - 1 - i) (length g - 1 - j)],
        grid !! i !! (j + o) == '#',
        grid !! (i + o) !! j == '#',
        grid !! (i + o) !! (j + o) == '#'
    ]

main = interact (show . squares . lines)
