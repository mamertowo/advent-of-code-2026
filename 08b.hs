
-- [)
sublist :: Int -> Int -> [a] -> [a]
sublist start amount = take amount . drop start

parseInput :: [String] -> (String, Int, Int)
parseInput [seedLine, startLine, lengthLine] = (
        afterSpace seedLine,
        (read . afterSpace . afterSpace) startLine + 100000000000000,
        (read . afterSpace . afterSpace) lengthLine
    )
    where
        afterSpace = drop 1 . dropWhile (/= ' ')

growUntil :: Int -> Int -> String -> String
growUntil size step s
    | size <= length s = s
    | otherwise        = 
        growUntil size (step + 1) (s ++ reverse (sublist (step-1) step s))

password :: (String, Int, Int) -> String
password (seed, start, length) = sublist (start-1) length grown
    where
        grown = growUntil (start + length + 23) 1 seed

main = interact (show . password . parseInput . lines)