import Data.List(find)

data Direction = DUp | DRight | DDown | DLeft

cantGo :: Direction -> [String] -> Int -> Int -> Bool
cantGo d mb i j = case d of
    DUp    -> i == 0     || elem (mb !! (i-1) !! j) ['#', '-', 'L', 'J']
    DRight -> j == m - 1 || elem (mb !! i !! (j+1)) ['#', '|', 'F', 'L']
    DDown  -> i == n - 1 || elem (mb !! (i+1) !! j) ['#', '-', 'F', '7']
    DLeft  -> j == 0     || elem (mb !! i !! (j-1)) ['#', '|', '7', 'J']
    where
        n = length mb
        m = length (mb !! i)

mustGo :: Direction -> [String] -> Int -> Int -> Bool
mustGo d mb i j = case d of
    DUp    -> i > 0     && elem (mb !! (i-1) !! j) ['|', 'F', '7']
    DRight -> j < m - 1 && elem (mb !! i !! (j+1)) ['-', '7', 'J']
    DDown  -> i < n - 1 && elem (mb !! (i+1) !! j) ['|', 'L', 'J']
    DLeft  -> j > 0     && elem (mb !! i !! (j-1)) ['-', 'F', 'L']
    where
        n = length mb
        m = length (mb !! i)



pieceForCase :: [([String] -> Int -> Int -> Bool, Char)]
pieceForCase = [
        ((cantGo DUp @& cantGo DLeft) @| (mustGo DDown @& mustGo DRight), 'F'),
        ((cantGo DUp @& cantGo DRight) @| (mustGo DLeft @& mustGo DDown), '7'),
        ((cantGo DDown @& cantGo DLeft) @| (mustGo DUp @& mustGo DRight), 'L'),
        ((cantGo DRight @& cantGo DDown) @| (mustGo DUp @& mustGo DLeft), 'J'),
        ((cantGo DRight @& cantGo DLeft) @| (mustGo DUp @& mustGo DDown), '|'),
        ((cantGo DUp @& cantGo DDown) @| (mustGo DRight @& mustGo DLeft), '-')
    ]
    where
        (p @& q) mb i j = (p mb i j) && (q mb i j) 
        (p @| q) mb i j = (p mb i j) || (q mb i j)


deduceOnce :: [String] -> [String]
deduceOnce mb = 
    [[d i j | j <- [0..length (mb !! i) - 1]] | i <- [0..length mb - 1]]
    where
        d i j | mb !! i !! j /= '.' = mb !! i !! j
              | otherwise = case find (\c -> fst c mb i j) pieceForCase of
                                Just (_, p) -> p
                                Nothing     -> '.'

deduce :: [String] -> [String]
deduce mb | mb == next = mb
          | otherwise  = deduce next
    where
        next = deduceOnce mb

pieceCost :: Char -> Integer
pieceCost '|' = 2
pieceCost '-' = 3
pieceCost 'F' = 5
pieceCost '7' = 7
pieceCost 'L' = 11
pieceCost 'J' = 13
pieceCost  _  = 0

cost :: [String] -> Integer
cost mb = sum [sum [c i j | j <- [0..m i - 1]] | i <- [0..n - 1]]
    where 
        c i j = pieceCost (mb !! i !! j) 
                * positionFactor (toInteger i) (toInteger j)

        positionFactor i j = 1 + i + (1000 * j)

        n = length mb
        m i = length (mb !! i)

main = interact (show . cost . deduce . lines)
