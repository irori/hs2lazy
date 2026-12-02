-- where-bound functions defined by several clauses or with guards.
describe n = sizeOf n ++ " " ++ parity n
  where sizeOf 0 = "zero"
        sizeOf k = "nonzero"
        parity k | mod k 2 == 0 = "even"
                 | otherwise    = "odd"

main = putStr (describe 0 ++ ", " ++ describe 7 ++ "\n")
