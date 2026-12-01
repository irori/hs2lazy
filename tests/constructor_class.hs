-- Constructor classes: a class over a type constructor (kind * -> *).
class Container f where
    cempty  :: f a
    cinsert :: a -> f a -> f a
    ctoList :: f a -> [a]

data Stack a = Stack [a]

instance Container Stack where
    cempty = Stack []
    cinsert x (Stack xs) = Stack (x : xs)
    ctoList (Stack xs) = xs

fill :: Container f => [a] -> f a
fill = foldr cinsert cempty

stackOf :: [Int] -> Stack Int
stackOf = fill

main = putStr (concatMap (\n -> show n ++ "\n") (ctoList (stackOf [1, 2, 3])))
