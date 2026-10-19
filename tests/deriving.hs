-- deriving clauses (Eq and Show), for enumerations, parameterized types,
-- infix constructors with a fixity declaration, and newtypes.
data Color = Red | Green | Blue deriving (Eq, Show)

data Shape = Circle Int | Rect Int Int deriving Show

data Pair a = Pair a a deriving (Eq, Show)

infixr 5 :::
data List a = Nil | a ::: List a deriving (Eq, Show)

newtype Name = Name String deriving (Eq, Show)

data Tree = Leaf | Node Tree Int Tree deriving (Eq, Show)

yesNo True = "yes"
yesNo False = "no"

main = do
    putStrLn (show Green ++ " " ++ show (Rect 2 3) ++ " " ++
              yesNo (Red == Red) ++ " " ++ yesNo (Red == Blue))
    print (Pair (Just (Circle 1)) Nothing)
    print [Pair 'a' 'b']
    print (1 ::: 2 ::: Nil)
    print (Pair (1 ::: Nil) Nil)
    print (Name "x\"y")
    print (Node (Node Leaf 1 Leaf) 2 Leaf)
    putStrLn (yesNo (Pair 1 2 == Pair 1 2) ++ " " ++ yesNo (Pair 1 2 == Pair 1 3) ++ " " ++
              yesNo ((1 ::: Nil) == (1 ::: Nil)) ++ " " ++ yesNo (Name "a" == Name "b") ++ " " ++
              yesNo (Node Leaf 1 Leaf == Node Leaf 1 Leaf))
