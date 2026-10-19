-- A variable bound to another variable must not be captured by an inner
-- binder of the same name.
data P = P Int Int deriving Show

-- The as-pattern u is x, and the lambda rebinds x.
f :: P -> Int -> P
f x = case x of
        u@(P _ _) -> \x -> u

-- The pattern rebinds x inside the as-pattern.
g :: P -> P
g x = case x of
        u@(P x _) -> u

-- Nested generators share the variable of the translation.
h :: [P] -> [P]
h ps = [u | u@(P n _) <- ps, Just _ <- [lookup n [(1, ())]]]

main :: IO ()
main = do print (f (P 1 2) 3)
          print (g (P 1 2))
          print (h [P 1 2, P 3 4])
