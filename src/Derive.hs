-- Expands deriving clauses into instance declarations (Haskell 98 Report,
-- chapter 10), for Eq and Show. The instances refer to Prelude entities as
-- Prelude.x, which Rename resolves (to x itself for a built-in).
module Derive (derive) where
import Parser

derive :: [Module] -> [Module]
derive ms = [Module m es is (concatMap (expand tds) tds) | Module m es is tds <- ms]

expand :: [TopDecl] -> TopDecl -> [TopDecl]
expand tds (DerivDecl (t, cs)) =
    case [d | DataDecl d@(_, t', _, _) <- tds, t' == t] of
      d : _ -> map (deriveClass fixities d) cs
      [] -> error ("no data declaration for deriving " ++ t)
    where fixities = [(o, f) | Decl (FixDecl (f, os)) <- tds, o <- os]
expand tds td = [td]

type DataDef = (Context, String, [String], [Constr])

deriveClass :: [(String, Fixity)] -> DataDef -> String -> TopDecl
deriveClass fe d "Eq" = deriveEq d
deriveClass fe d "Show" = deriveShow fe d
deriveClass fe d c = error ("cannot derive " ++ c)

instanceOf :: String -> DataDef -> [Decl] -> TopDecl
instanceOf cls (_, t, vs, _) ds =
    InstDecl ([(cls, TyVar v) | v <- vs], cls, foldl TyAp (TyCon t) (map TyVar vs), ds)

fieldVars :: String -> Int -> [String]
fieldVars x n = [x ++ show i | i <- [1..n]]

deriveEq :: DataDef -> TopDecl
deriveEq d@(_, _, _, cs) = instanceOf "Eq" d (map clause cs ++ rest)
    where clause (c, ts) =
              VarDecl ("==", [PCon c (map PVar xs), PCon c (map PVar ys)],
                       Rhs (conj [ap2 (Var "Prelude.==") (Var x) (Var y)
                                  | (x, y) <- zip xs ys]) [])
              where xs = fieldVars "x" (length ts)
                    ys = fieldVars "y" (length ts)
          rest = if length cs > 1
                 then [VarDecl ("==", [Wildcard, Wildcard], Rhs (Con "False") [])]
                 else []
          conj [] = Con "True"
          conj es = foldr1 (ap2 (Var "Prelude.&&")) es

deriveShow :: [(String, Fixity)] -> DataDef -> TopDecl
deriveShow fe d@(_, _, _, cs) = instanceOf "Prelude.Show" d (map clause cs)
    where clause (c, []) =
              VarDecl ("showsPrec", [Wildcard, PCon c []], Rhs (showString c) [])
          clause (c@(':':_), [_, _]) =
              VarDecl ("showsPrec", [PVar "d", PCon c [PVar "x1", PVar "x2"]],
                       Rhs (showParen p [showsPrec (p + 1) "x1",
                                         showString (" " ++ c ++ " "),
                                         showsPrec (p + 1) "x2"]) [])
              where p = case lookup c fe of
                          Just f -> precedence f
                          Nothing -> 9
          clause (c, ts) =
              VarDecl ("showsPrec", [PVar "d", PCon c (map PVar xs)],
                       Rhs (showParen 10 (showString (c ++ " ") : fields)) [])
              where xs = fieldVars "x" (length ts)
                    fields = foldr1 (\f fs -> f ++ [showChar ' '] ++ fs)
                                    [[showsPrec 11 x] | x <- xs]
          showParen p fs = ap2 (Var "Prelude.showParen")
                               (ap2 (Var "Prelude.>") (Var "d") (LitInt p))
                               (foldr1 (ap2 (Var "Prelude..")) fs)
          showsPrec p x = ap2 (Var "Prelude.showsPrec") (LitInt p) (Var x)
          showString s = Ap (Var "Prelude.showString") (LitStr s)
          showChar c = Ap (Var "Prelude.showChar") (LitChar [c])
