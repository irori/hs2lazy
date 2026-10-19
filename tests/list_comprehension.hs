-- List comprehensions with generators, guards, let and refutable patterns.
pairs = [(x, y) | x <- [1, 2, 3], y <- "ab", x > 1]

showPair (x, y) = show x ++ [y]

justs = [x * k | let k = 10, Just x <- [Just 1, Nothing, Just 3]]

main = putStr (unlines (map showPair pairs) ++ show justs ++ "\n")
