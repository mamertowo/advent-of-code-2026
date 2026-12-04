waypointDistance :: Char -> Char -> Int
waypointDistance s t = 1 + length (takeWhile (/= t) (drop 1 (dropWhile (/= s) "roygbvroygbv")))

travelDistance :: Char -> String -> Int
travelDistance _ ['\n'] = 0
travelDistance s (t:cs) = waypointDistance s t + travelDistance t cs

main = interact (show . (travelDistance 'r'))
