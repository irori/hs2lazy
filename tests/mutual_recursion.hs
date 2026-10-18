-- Mutually recursive top-level functions and local bindings.
isEven 0 = True
isEven n = isOdd (n - 1)

isOdd 0 = False
isOdd n = isEven (n - 1)

showBool True = "True"
showBool False = "False"

pingPong n = ping n
  where ping k = if k == 0 then "ping" else pong (k - 1)
        pong k = if k == 0 then "pong" else ping (k - 1)

main = putStr (showBool (isEven 10) ++ " " ++ showBool (isOdd 7) ++ " " ++
               showBool (isEven 7) ++ " " ++ pingPong 5 ++ "\n")
