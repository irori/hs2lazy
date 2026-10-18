-- Lexical syntax: nested comments, escapes, string gaps, numeric literals,
-- tabs, and operators that start with dashes.
{- a comment {- nested -} still a comment -}

(-->) :: Int -> Int -> Int
(-->) a b = a * 10 + b

escapes = "\72\x69\o41\&1\
          \ \"q\"\t\\"

f x = y + z
  where y = x
	z = 0x10 + 0o10 -- this line starts with a tab (column 9)

main = putStr (escapes ++ " " ++ show (1 --> 2) ++ " " ++ show (f 1)
               ++ [' ', '\'', '\65', '"'] ++ "\n")
