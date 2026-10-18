-- Arithmetic whose results exceed 256 (literals stay within 0..256).
fact 0 = 1
fact n = n * fact (n - 1)

main = putStr (show (250 * 4 + 24) ++ " " ++ show (fact 7) ++ " " ++
               show (div (fact 7) 9) ++ "\n")
