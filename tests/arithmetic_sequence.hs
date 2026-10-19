-- Arithmetic sequences: [a..b], [a..], [a,b..c] and [a,b..].
main = putStr (show (sum [1..10]) ++ " " ++ show (take 3 [5..]) ++ " " ++
               show [1, 3 .. 10] ++ " " ++ show [10, 7 .. 1] ++ " " ++
               show [5, 4 .. 5] ++ " " ++ show [3 .. 1] ++ " " ++
               show (take 3 [0, 5 ..]) ++ " " ++ ['a' .. 'e'] ++ "\n")
