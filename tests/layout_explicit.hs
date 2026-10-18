-- Explicit braces and semicolons, mixed with layout. An explicit close
-- brace also ends an implicit block nested in the braces.
f x = let { y = x + 1; z = y * 2 } in z

g x = case x of { 0 -> "zero"; 1 -> "one"; _ -> "many" }

h x = let { y = case x of 0 -> 10 } in y + 1

k x = r
  where { r = s + 1 ;
          s = x * 3 }

main = putStr (show (f 3) ++ " " ++ g 0 ++ " " ++ g 1 ++ " " ++ g 5 ++ " "
               ++ show (h 0) ++ " " ++ show (k 2) ++ "\n")
