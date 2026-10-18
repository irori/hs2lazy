-- Tuples: construction and pattern matching.
swap (a, b) = (b, a)

quotRem' n d = (div n d, mod n d)

third (_, _, c) = c

showPair (a, b) = show a ++ " " ++ show b

main = putStr (showPair (quotRem' 17 5) ++ " " ++ fst (swap (1, "swapped")) ++
               " " ++ third (1, 'x', "third") ++ "\n")
