-- Pattern bindings such as `(q, r) = ...` at the top level, in where and let,
-- with nested patterns; and variables that shadow the binding being defined.
quotRem' n d = (div n d, mod n d)

(top, _) = quotRem' 20 3

shadow = let f f = f + 1 in f 2

main = putStr (show q ++ " " ++ show r ++ " " ++ show top ++ " " ++ show (a + b + c) ++
               " " ++ show shadow ++ " " ++ rest ++ "\n")
  where (q, r) = quotRem' 17 5
        (a, (b, Just c)) = let (x : y : _) = [1, 2, 3] in (x, (y, Just 10))
        _ : rest = "xyz"
