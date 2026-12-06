import Data.List (isInfixOf, nub, find)
import Numeric (showOct)
import Data.Maybe (fromMaybe)

data Button = Ap Int | Mul Int | Div Int | Rep Int Int | Oct | Bksp

replace :: String -> String -> String -> String
replace o r ""     = ""
replace o r (s:ss) | take (length o) (s:ss) == o = r ++ replace o r (drop (length o) (s:ss))
                   | otherwise                   = s : replace o r ss 

press :: Int -> Button -> Int
press n b = case b of
    Ap   m   -> if n == 0 then m else read (show n ++ show m) 
    Mul  m   -> n * m
    Div  m   -> n `div` m
    Rep  o r -> read (replace (show o) (show r) (show n))
    Oct      -> read (showOct n "")
    Bksp     -> n `div` 10

neighbors :: Int -> [Button] -> [Int]
neighbors n = (filter ((< 5) . length . show)) . (map (press n))

possibleNumbers :: [Int] -> [Int] -> [Button] -> [Int]
possibleNumbers ss []     _  = ss
possibleNumbers ss (n:ns) bs | elem n ss = possibleNumbers ss ns bs
                             | otherwise = possibleNumbers (n:ss) (ns ++ neighbors n bs) bs

parseButton :: String -> Button
parseButton s | s == "bksp"      = Bksp
              | s == "oct"       = Oct
              | isInfixOf "->" s = Rep (read (takeWhile (/= '-') s)) (read (drop 1 (dropWhile (/= '>') s)))
              | head s == '/'    = Div (read (drop 1 s))
              | head s == '*'    = Mul (read (drop 1 s))
              | otherwise        = Ap (read s)

main = interact (
        show                              .
        sum                               . 
        (possibleNumbers [] [0])          . 
        (map parseButton)                 . 
        (map (init . (drop 1)))           . 
        words
    )
