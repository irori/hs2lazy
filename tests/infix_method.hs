-- Instance methods defined in infix form.
data Point = Point Int Int

instance Eq Point where
    Point a b == Point c d = a == c && b == d

yesNo True = "yes"
yesNo False = "no"

main = putStr (yesNo (Point 1 2 == Point 1 2) ++ " " ++
               yesNo (Point 1 2 == Point 2 1) ++ "\n")
