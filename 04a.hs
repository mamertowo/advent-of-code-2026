matches :: String -> String -> Bool
matches "" ""         = True
matches (t:ts) (p:ps) = (t == p || p == '?' || t == '?') && matches ts ps

matched :: String -> String -> String
matched ""     ""     = ""
matched (t:ts) (p:ps) | t == p || t == '?' = p : matched ts ps
                      | p == '?'           = t : matched ts ps

canPrintWithPattern :: String -> String -> Bool
canPrintWithPattern _ "" = True
canPrintWithPattern p b  | lp <= lb  = matches (take lp b) p && canPrintWithPattern (matched (take lp b) p) (drop lp b)
                         | otherwise = matches b (take lb p)
    where
        lp = length p
        lb = length b

-- Haskell tira warning por head pero esa lista segurisimo tiene por lo menos un elemento 
-- (con i = length b). Me molesta esa warning pero no quiero cambiar el codigo porque 
-- creo que quedo re bonito asi
barcodeInstructions :: String -> Int
barcodeInstructions b = head [i | i <- [1..length b], canPrintWithPattern (take i b) b]

totalInstructions :: [String] -> Int
totalInstructions = sum . (map barcodeInstructions)

main = interact (show . totalInstructions . lines)
