-- do notation in the Maybe and list monads: binds, let, a refutable pattern
-- (whose failure calls fail) and a statement without a bind.
safeDiv :: Int -> Int -> Maybe Int
safeDiv _ 0 = Nothing
safeDiv a b = Just (div a b)

calc a b c = do
    x <- safeDiv a b
    let z = x * 2
    y <- safeDiv z c
    return (x + y)

firstJust :: [Maybe Int] -> Maybe Int
firstJust ms = do
    (Just x : _) <- Just ms
    Just ()
    return x

pairs = do { x <- [1, 2]; y <- "ab"; return (x, y) }

showMaybe Nothing = "Nothing"
showMaybe (Just n) = "Just " ++ show n

main = putStr (showMaybe (calc 100 5 2) ++ " " ++ showMaybe (calc 100 0 2) ++ " " ++
               showMaybe (firstJust [Just 3]) ++ " " ++
               showMaybe (firstJust [Nothing]) ++ " " ++
               concat [show x ++ [y] | (x, y) <- pairs] ++ "\n")
