-- User-defined operators, chained with lambdas (a hand-written monad bind).
data Result a = Ok a Int | Err String

(>>-) :: Result a -> (a -> Int -> Result b) -> Result b
(>>-) (Ok x n) k = k x n
(>>-) (Err e) k = Err e

step :: Int -> Result Int
step n = if n < 100 then Ok (n * 2) (n + 1) else Err "too big"

run n = step n >>- \a n1 ->
        step a >>- \b n2 ->
        Ok (a + b) n2

showResult (Ok x n) = show x ++ " " ++ show n
showResult (Err e) = e

main = putStr (showResult (run 3) ++ ", " ++ showResult (run 60) ++ "\n")
