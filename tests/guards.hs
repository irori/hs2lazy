-- Guards in function definitions and case alternatives.
classify n
    | n < 10    = "small"
    | n < 100   = "medium"
    | otherwise = "large"

sign n = case n of
           k | k < 5     -> "below"
             | k == 5    -> "five"
             | otherwise -> "above"

main = putStr (unlines (map classify [5, 50, 200] ++ map sign [3, 5, 8]))
