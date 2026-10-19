-- Operator sections, left and right, including backquoted functions.
main = putStr (concatMap show (map (+ 1) [1, 2, 3]) ++ " " ++
               concatMap show (map (10 -) [1, 2]) ++ " " ++
               concatMap show (map (`div` 2) [7, 9]) ++ " " ++
               concatMap show (map (100 `div`) [7, 9]) ++ " " ++
               map (: []) "ab" !! 1 ++ "\n")
