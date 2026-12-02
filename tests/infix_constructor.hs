-- Constructors declared in infix form, a function defined with a
-- parenthesized left-hand side, and a binding of an as-pattern.
infixr 5 :+:

data Expr = Lit Int | Expr :+: Expr | Expr `Times` Expr

eval :: Expr -> Int
eval (Lit n) = n
eval (a :+: b) = eval a + eval b
eval (a `Times` b) = eval a * eval b

(<.>) :: (Int -> Int) -> (Int -> Int) -> Int -> Int
(f <.> g) x = f (g x)

main = putStr (show (eval (Lit 1 :+: Lit 2 `Times` Lit 3 :+: Lit 4)) ++ " " ++
               show (((+ 1) <.> (* 2)) 5) ++ " " ++ show (fst whole + snd whole) ++ "\n")
    where whole@(a, b) = (3, 4)
