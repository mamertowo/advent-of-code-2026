import Data.List (sort)

count :: (Eq a) => [a] -> a -> Int
count [] _     = 0
count (x:xs) e = if x == e then 1 + count xs e else count xs e

-- Tambien, count xs e = length (filter (== e) xs)

-- Esto ya existe pero ya que estoy lo vuelvo a escribir
-- (no preserva el orden, invierte)
nubAux :: (Eq a) => [a] -> [a] -> [a]
nubAux []     r = r
nubAux (x:xs) r = if elem x r then nubAux xs r else nubAux xs (x:r)

nub :: (Eq a) => [a] -> [a]
nub l = nubAux l []

tripleMode :: (Ord a) => [a] -> [a]
tripleMode input = map snd (take 3 (reverse (sort 
        [(count input e, e) | e <- nub input]
    )))

prod :: [Int] -> Int
prod []     = 1
prod (x:xs) = x * prod xs

-- main = getContents >>= \ s -> tripleMode (lines s)
main = interact (\ input -> show (
        prod (map read (tripleMode (lines input)))
    ))
