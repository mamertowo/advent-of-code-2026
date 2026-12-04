import Data.List (sort, delete)

count :: (Eq a) => a -> [a] -> Int
count e = length . (filter (== e))

waypointDistance :: Char -> Char -> Int
waypointDistance s t = 1 + length (takeWhile (/= t) (drop 1 (dropWhile (/= s) "roygbvroygbv")))

furthestAvailable :: Char -> String -> Char
furthestAvailable s available = snd (maximum [(waypointDistance s t, t) | t <- "roygbv", elem t available])

maxDistance :: Char -> String -> Int
maxDistance _ ['\n']    = 0
maxDistance s available = waypointDistance s t + 
                          ((count t (delete t available)) * 6) + 
                          maxDistance t (filter (/= t) available)
    where t = furthestAvailable s available

main = interact (show . (maxDistance 'r'))
