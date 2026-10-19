module Main where
import Data.Char (toLower)
import System.Environment
import System.IO
import Syntax
import qualified Lexer as L
import qualified Parser as P
import Rename (rename)
import Derive (derive)
import qualified Static as S
import qualified Type as T
import Compiler (programToExpr, expandCon, skiCompile)
import PatComp (compilePatternMatch)
import Optimizer (optimizeExpr)
import Builtin (expandBltin)
import PPrint (showProgram)

compile s = (prog, as ++ a, expr2, ski2, ce')
    where (prog, is, ce', as) = S.analyze ce topdecls
          topdecls = P.Decl (P.VarDecl ("@main", [], P.Rhs (P.Ap (P.Var "runIO") (P.Var "Main.main")) []))
                     : rename (derive (P.parse (L.lexer s)))
          as' = as ++ T.preludeAssumptions
          (a, prog') = T.tiProgram ce' as' prog
          prog2 = ([],[is]):prog'
          prog3 = compilePatternMatch prog2
          expr1 = expandCon $ programToExpr prog3
          expr2 = optimizeExpr expr1
          ski1 = skiCompile expr2
          ski2 = expandBltin ski1
          Just ce = T.addCoreClasses T.initialEnv

-- The only I/O is reading the source, so that a version of hs2lazy compiled
-- by itself can be main = interact translate (with the files concatenated).
main :: IO ()
main = do source <- argf
          putStr (translate source)

translate :: String -> String
translate source = insertNewline 80 (map toLower (show e)) ++ "\n"
    where (p, as, p', e, ce) = compile source

insertNewline :: Int -> String -> String
insertNewline n [] = []
insertNewline n s = let (line, s') = splitAt n s
                    in (line ++ '\n' : insertNewline n s')

argf :: IO String
argf = do argv <- getArgs
          if argv == []
             then getContents
             else do conts <- mapM getFileContents argv
                     return (concat conts)

getFileContents :: String -> IO String
getFileContents fname = do handle <- openFile fname ReadMode
                           hGetContents handle
