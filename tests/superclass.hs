-- Superclass: a function constrained by a subclass uses superclass methods,
-- also through two levels.
class Shape a where
    area :: a -> Int

class Shape a => Solid a where
    height :: a -> Int

class Solid a => Heavy a where
    density :: a -> Int

volume :: Solid a => a -> Int
volume x = area x * height x

weight :: Heavy a => a -> Int
weight x = volume x * density x + area x

data Box = Box Int Int Int

instance Shape Box where
    area (Box w d _) = w * d

instance Solid Box where
    height (Box _ _ h) = h

instance Heavy Box where
    density _ = 5

main = putStr (show (volume (Box 2 3 4)) ++ " " ++ show (weight (Box 2 3 4)) ++ "\n")
