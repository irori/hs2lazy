-- Layout rule parse-error(t): a case expression closed by a parenthesis.
g x = (case x of 0 -> "zero"; _ -> "other") ++ "!"

main = putStr (g 0 ++ " " ++ g 1 ++ "\n")
