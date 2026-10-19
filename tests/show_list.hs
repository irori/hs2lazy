-- show for lists, strings, characters and Bool.
main = putStr (show [1, 2, 3] ++ " " ++ show "a\"b\\c\n" ++ " " ++
               show 'x' ++ show '\'' ++ show '"' ++ " " ++
               show [True, False] ++ " " ++ show ([] :: [Int]) ++ " " ++
               show ["ab", "c"] ++ "\n")
