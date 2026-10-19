module Compiler where
import Data.List (intersect)
import Syntax
import PatComp (compilePatternMatch)
import PPrint () -- for (Show Expr)
import Optimizer (substVar)
import Builtin (builtins)

programToExpr :: Program -> Expr
programToExpr bgs = linkProgram (regroup (init bgs)) (mainExpr (last bgs))
    where mainExpr :: BindGroup -> Expr
          mainExpr bg = case bindings bg of
                        [("@main", [([], Rhs e)])] -> e
                        _ -> error "Illegal program entry point"

-- Top-level bindings are kept in an environment: a complete binary tree of
-- pairs (\p -> p l r) whose leaves are the global values (initially I, which
-- is never read; a leaf is filled before it is used). Each bind group becomes
-- a closed function that takes the environment of the preceding groups and
-- returns it with the group's values added; references to earlier globals
-- become lookups in the environment it takes:
--
--   main' (gN (... (g2 (g1 I))))
--     where gK = \@env -> let <group K, globals replaced by lookups in @env>
--                         in <@env with group K added>
--           main' = \@env -> <main, globals replaced by lookups in @env>
--
-- Each group is abstracted on its own, so the output size and the compile
-- time are linear in the number of definitions. A lookup costs two
-- reductions per tree level.
linkProgram :: [BindGroup] -> Expr -> Expr
linkProgram bgs main =
    Ap (envFun main) (foldl (flip Ap) (Var "I") (map linkGroup bgs))
    where globals = concat (map (map fst . bindings) bgs)
          slots = zip globals [0..]
          depth = treeDepth (length globals)
          path i = case lookup i slots of
                     Just n -> slotPath depth n
                     Nothing -> error ("unknown global " ++ i)
          linkGroup bg = envFun (Let bg (addGlobals (map fst (bindings bg))))
          envFun e = Lambda ([PVar (stepName 0)],
                             Rhs (useGlobals (freeVars e) e))
          useGlobals vs e = foldr (\v -> substVar (getE (path v) (Var (stepName 0))) v)
                                  e (vs `intersect` globals)
          -- @env.1, @env.2, ... are @env with the group's values added
          addGlobals is = foldr add (Var (stepName (length is))) (zip is [1..])
              where add (i, n) e = letE (stepName n)
                                    (putE (path i) (Var (stepName (n - 1))) (Var i)) e
          stepName 0 = "@env"
          stepName n = "@env." ++ show n

letE :: Id -> Expr -> Expr -> Expr
letE i v e = Let ([], [[(i, [([], Rhs v)])]]) e

treeDepth :: Int -> Int
treeDepth n = if n <= 2 then 1 else 1 + treeDepth ((n + 1) `div` 2)

-- The path from the root to the n-th leaf; True means the right subtree.
slotPath :: Int -> Int -> [Bool]
slotPath depth n = [odd (n `div` (2 ^ (depth - j))) | j <- [1 .. depth]]

getE :: [Bool] -> Expr -> Expr
getE bs env = foldl (\e b -> Ap e (selector b)) env bs

-- env is copied, so it must be a small expression.
putE :: [Bool] -> Expr -> Expr -> Expr
putE [] env v = v
putE (False:bs) env v = pairE (putE bs (Ap env (selector False)) v)
                              (Ap env (selector True))
putE (True:bs) env v = pairE (Ap env (selector False))
                             (putE bs (Ap env (selector True)) v)

pairE :: Expr -> Expr -> Expr
pairE l r = Lambda ([PVar "@p"], Rhs (ap (Var "@p") [l, r]))

selector :: Bool -> Expr
selector False = Var "K"
selector True = Ap (Var "K") (Var "I")

regroup :: [BindGroup] -> [BindGroup]
regroup bgs = [([], [is]) | is <- iss]
    where iss = dependency (concat (map bindings bgs))

expandCon :: Expr -> Expr
expandCon e@(Var _) = e
expandCon e@(Lit _) = e
expandCon (Ap e1 e2) = Ap (expandCon e1) (expandCon e2)
expandCon (Let bg e) = Let (expandConBG bg) (expandCon e)
expandCon (Lambda (vs, Rhs e)) = Lambda (vs, Rhs (expandCon e))
expandCon (ESign e sc) = (ESign (expandCon e) sc)
-- A constructor is &con q p k, where k is its arity and p and q are the
-- numbers of constructors before and after it. &con builds the Scott
-- encoding from them (see Builtin), and lazyk replaces it with a native
-- combinator.
expandCon (Con con) = ap (Var "&con") (map (Lit . LitInt) [n - tag, tag - 1, k])
    where k = conArity con
          n = tyconNumCon $ conTycon con
          tag = if conTag con < 1 then error ("bad tag " ++ conName con) else conTag con

expandConBG :: BindGroup -> BindGroup
expandConBG (es, iss) = (es', map expandConImpls iss)
    where es' = [(i, sc, map expandConAlt alts) | (i, sc, alts) <- es]
          expandConImpls is = [(i, map expandConAlt alts) | (i, alts) <- is]
          expandConAlt (ps, rhs) = (ps, expandConRhs rhs)
          expandConRhs (Rhs e) = Rhs (expandCon e)
          expandConRhs (Where bg rhs) = Where (expandConBG bg)
                                              (expandConRhs rhs)
          expandConRhs (Guarded pairs) = Guarded [(expandCon c, expandCon e)
                                                  | (c, e) <- pairs]

skiCompile :: Expr -> SKI
skiCompile = compileExpr

compileExpr :: Expr -> SKI
compileExpr (Ap e1 e2) = compileExpr e1 `SAp` compileExpr e2
compileExpr (Let bg e)
    = case map compileDef (bindings bg) of
      [(i, v)] -> case (abstract i e') of
                  SVar "K" `SAp` _ -> e'
                  e''              -> e'' `SAp` removeSelfRec i v
      defs     -> compileMultipleDefs e' defs
    where e' = compileExpr e
compileExpr (Lambda a) = compileAlt a
compileExpr (Var i) = SVar i
compileExpr (Lit l) = SLit l
compileExpr (Con con) = SCon (conTag con) (conArity con)
compileExpr e = error ("compileExpr: " ++ show e)

compileDef :: (Id, [Alt]) -> (Id, SKI)
compileDef (i, [a]) = (i, compileAlt a)

removeSelfRec :: Id -> SKI -> SKI
removeSelfRec i e
    | refers i e = SVar "Y" `SAp` abstract i e
    | otherwise  = e

compileMultipleDefs :: SKI -> [(Id, SKI)] -> SKI
compileMultipleDefs e defs
    | not $ any (flip refers e) (map fst defs) = e
    | otherwise = SAp lhs rhs
    where (is, vals) = unzip defs
          lhs = uAbs is e
          rhs = SVar "Y" `SAp` uAbs is (mklist vals)
          mklist []     = SVar "nil"
          mklist (x:xs) = SVar "cons" `SAp` x `SAp` mklist xs

uAbs :: [Id] -> SKI -> SKI
uAbs [] e     = SVar "K" `SAp` e
uAbs (i:is) e = SVar "U" `SAp` abstract i (uAbs is e)

compileAlt :: Alt -> SKI
compileAlt ([], Rhs e) = compileExpr e
compileAlt (PVar v : as, e) = abstract v (compileAlt (as, e))
compileAlt (p:ps, e) = error ("malformed pattern " ++ show p)

abstract :: Id -> SKI -> SKI
abstract i e = orK e (abstract' i e)

-- Nothing if i does not occur in the term. Checking occurrences and
-- abstracting in one pass keeps abstraction linear in the term size.
abstract' :: Id -> SKI -> Maybe SKI
abstract' i (SVar i') | i == i' = Just (SVar "I")
abstract' i (SAp e1 e2) =
    case (abstract' i e1, abstract' i e2) of
      (Nothing, Nothing) -> Nothing
      (Nothing, Just (SVar "I"))
          | not (unsharable e1) -> Just e1  -- \i -> e1 i = e1
      (Nothing, a2)      -> Just (sap (SVar "S") [unshared e1, orK e2 a2])
      (a1, a2)           -> Just (sap (SVar "S") [orK e1 a1, orK e2 a2])
abstract' i _ = Nothing

-- \i -> e, where e does not contain i and is applied to a term that
-- contains i. K e would share e among all applications of the abstraction.
-- If e is a partial application, such as f x in \y -> f x y, the reducer
-- rewrites e in place to a closure of f x. In a recursive function, each
-- call then adds a closure to a chain that stays alive. Thus the
-- applications on the spine of e are built again for each application.
-- Their arguments are shared.
unshared :: SKI -> SKI
unshared e@(SAp e1 e2)
    | unsharable e = sap (SVar "S") [unshared e1, SVar "K" `SAp` e2]
unshared e = SVar "K" `SAp` e

-- An application that may be reduced in place (its head is not one of S, K
-- and I, which hs2lazy only applies to fewer arguments than they take) and
-- that has a variable of the function being compiled. A constant, such as a
-- global looked up in the environment or a constructor, can be shared: what
-- it reduces to has no variable that could start a chain.
unsharable :: SKI -> Bool
unsharable e@(SAp _ _) = reducible e && not (constant e)
    where reducible (SAp e _) = reducible e
          reducible (SVar v) = v `notElem` ["S", "K", "I"]
          reducible _ = False
          constant (SAp e1 e2) = constant e1 && constant e2
          constant (SVar v) = v `elem` ["S", "K", "I", "error"]
                              || take 4 v == "@env"
                              || v `elem` map fst builtins
          constant _ = True
unsharable _ = False

orK :: SKI -> Maybe SKI -> SKI
orK e (Just e') = e'
orK e Nothing   = SVar "K" `SAp` e

refers :: Id -> SKI -> Bool
refers i (SVar i')   = i == i'
refers i (SAp e1 e2) = refers i e1 || refers i e2
refers i (SLit _)    = False
refers i (SCon _ _)  = False
