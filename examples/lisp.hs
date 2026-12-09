-- Tiny lisp interpreter

import Prelude hiding (read)
import Data.Char (ord, isDigit)
import System.IO

------------------
-- Lisp Objects --
------------------
data Object = Cons Object Object
            | Number Int
            | Symbol String
            | Proc ([Object] -> Lisp Object)

instance Show Object where
    showsPrec _ (Cons a d) = showChar '(' . shows a . showTail d
      where showTail (Cons x y) = showChar ' ' . shows x . showTail y
            showTail (Symbol "nil") = showChar ')'
            showTail o = showString " . " . shows o . showChar ')'
    showsPrec _ (Number n) = shows n
    showsPrec _ (Symbol s) = showString s
    showsPrec _ (Proc _) = showString "<procedure>"

nil, t :: Object
nil = Symbol "nil"
t = Symbol "t"

isTrue :: Object -> Bool
isTrue (Symbol "nil") = False
isTrue _ = True

eq :: Object -> Object -> Bool
eq (Number n) (Number m) = n == m
eq (Symbol s) (Symbol s') = s == s'
eq _ _ = False

fromList :: [Object] -> Object
fromList = foldr Cons nil

toList :: Object -> [Object]
toList (Cons a d) = a : toList d
toList _ = []

------------
-- Reader --
------------
read :: String -> (Object, String)
read (c:s) | c `elem` " \n" = read s
read ('(':s) = readItems [] s
  where readItems os (')':s') = (fromList (reverse os), s')
        readItems os s' = let (o, s'') = read s' in readItems (o:os) s''
read ('\'':s) = let (o, s') = read s in (fromList [Symbol "quote", o], s')
read s = case span isDigit s of
           ([], _) -> let (sym, s') = break (`elem` " \n()") s in (Symbol sym, s')
           (digits, s') -> (Number (foldl (\n d -> n * 10 + ord d - ord '0') 0 digits), s')

----------------------
-- Evaluation Monad --
----------------------
type Vars = [(String, Object)]

newtype Lisp a = Lisp (Vars -> Either String (a, Vars))

runLisp :: Lisp a -> Vars -> Either String (a, Vars)
runLisp (Lisp f) = f

instance Functor Lisp where
    fmap f m = m >>= return . f

instance Applicative Lisp where
    pure x = Lisp (\vs -> Right (x, vs))
    mf <*> mx = mf >>= \f -> fmap f mx

instance Monad Lisp where
    m >>= k = Lisp (\vs -> case runLisp m vs of
                             Left err -> Left err
                             Right (x, vs') -> runLisp (k x) vs')

throw :: String -> Lisp a
throw err = Lisp (\_ -> Left err)

getVars :: Lisp Vars
getVars = Lisp (\vs -> Right (vs, vs))

setVar :: String -> Object -> Lisp ()
setVar v o = Lisp (\vs -> Right ((), (v, o) : vs))

---------------
-- Evaluator --
---------------
type Env = [(String, Object)]

makeProcedure :: Object -> Object -> Env -> Object
makeProcedure params body env =
    Proc (\args -> eval (zip [v | Symbol v <- toList params] args ++ env) body)

eval :: Env -> Object -> Lisp Object
eval env (Symbol v) = case lookup v env of
    Just o -> return o
    Nothing -> getVars >>= maybe (throw ("unbound variable " ++ v)) return . lookup v
eval env (Cons (Symbol "lambda") (Cons params (Cons body _))) =
    return (makeProcedure params body env)
eval _ (Cons (Symbol "quote") (Cons o _)) = return o
eval env (Cons (Symbol "if") (Cons e1 (Cons e2 (Cons e3 _)))) = do
    v <- eval env e1
    eval env (if isTrue v then e2 else e3)
eval env (Cons f es) = do
    op <- eval env f
    args <- mapM (eval env) (toList es)
    case op of
      Proc p -> p args
      _ -> throw "apply: unknown procedure type"
eval _ o = return o

-----------------------
-- Builtin Functions --
-----------------------
primitive :: String -> [Object] -> Either String Object
primitive "cons" [a, b] = Right (Cons a b)
primitive "car" [Cons a _] = Right a
primitive "cdr" [Cons _ d] = Right d
primitive "atom" (Cons _ _ : _) = Right nil
primitive "atom" _ = Right t
primitive "eq" [a, b] = Right (if eq a b then t else nil)
primitive "+" [Number n, Number m] = Right (Number (n + m))
primitive "-" [Number n, Number m] = Right (Number (n - m))
primitive "*" [Number n, Number m] = Right (Number (n * m))
primitive "/" [Number _, Number 0] = Left "division by zero"
primitive "/" [Number n, Number m] = Right (Number (div n m))
primitive "mod" [Number _, Number 0] = Left "division by zero"
primitive "mod" [Number n, Number m] = Right (Number (mod n m))
primitive _ _ = Left "invalid argument"

primSet :: [Object] -> Lisp Object
primSet [Symbol v, o] = setVar v o >> return o
primSet _ = throw "set: invalid argument"

initialVars :: Vars
initialVars = ("set", Proc primSet) : ("nil", nil) :
    [(name, Proc (either (\err -> throw (name ++ ": " ++ err)) return . primitive name))
    | name <- words "cons car cdr atom eq + - * / mod"]

----------
-- REPL --
----------
repl :: Vars -> String -> String
repl vars input = "> " ++ case read input of
    (Symbol "", []) -> ""
    (Cons (Symbol "defun") (Cons (Symbol name) (Cons params (Cons body _))), rest) ->
        name ++ "\n" ++ repl ((name, makeProcedure params body []) : vars) rest
    (e, rest) -> case runLisp (eval [] e) vars of
        Left err -> err ++ "\n" ++ repl vars rest
        Right (o, vars') -> shows o "\n" ++ repl vars' rest

main :: IO ()
main = hSetBuffering stdout NoBuffering >> interact (repl initialVars)
