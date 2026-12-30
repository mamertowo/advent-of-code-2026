import Data.List(isPrefixOf)
import Data.Char(isSpace)

data Operation = Add Integer | SubFrom Integer
data Condition = LessThan Integer | GreaterThan Integer

type Instruction = (Operation, Maybe Condition)

parseProgram :: [String] -> [Instruction]
parseProgram = map (parseInstruction . (drop 6))
    where
        parseInstruction s = let (o, c) = span (/= 'i') s
                             in (parseOperation o, parseCondition c)
        
        parseOperation o 
            | isPrefixOf "acc" o = Add (read (drop 6 o))
            | otherwise          = SubFrom (read (takeWhile (not . isSpace) o))

        parseCondition "" = Nothing
        parseCondition c  | elem '<' c = Just (LessThan n)
                          | elem '>' c = Just (GreaterThan n)
            where 
                n = read (drop 9 c)

run :: Integer -> Operation -> Integer
run n (Add m)     = n + m
run n (SubFrom m) = m - n

runProgram :: Integer -> [Instruction] -> Integer
runProgram n []                = n
runProgram n ((o, Nothing):is) = runProgram (run n o) is
runProgram n ((o, Just (LessThan m)):is) 
    | n < m     = runProgram (run n o) is
    | otherwise = runProgram n is
runProgram n ((o, Just (GreaterThan m)):is) 
    | n > m     = runProgram (run n o) is
    | otherwise = runProgram n is

main = interact (show . runProgram 2026 . parseProgram . lines)
