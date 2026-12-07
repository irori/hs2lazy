-- Resolves the names of a program of several modules, so that the later
-- stages see one flat namespace. An entity defined in module M is named
-- "M.x", except that the entities of the Prelude keep their names, which
-- the built-in names (Int, +, Eq, ...) and the later stages rely on. Local
-- variables keep their names. A name that is not found anywhere is left as
-- it is: it is a built-in, or the type checker reports it.
module Rename (rename) where
import Data.List (nub, (\\))
import Parser
import qualified Map as M

-- Unqualified or qualified names in scope, with the internal names they
-- may denote.
type Names = M.Map String [String]

-- An entity's name and internal name.
type Entity = (String, String)

-- Values (variables, constructors, methods) and types (incl. classes).
type Entities = ([Entity], [Entity])

-- The module name, the module's own top-level names (values, types), and
-- the imported names (values, types). Own names come first, so that a
-- definition is not ambiguous with a Prelude entity that the Haskell 98
-- Prelude does not have.
data Scope = Scope String Names Names Names Names

-- For each module, its top-level entities and its exports; for each type
-- and class (by internal name), its constructors or methods.
data Global = Global (M.Map String Entities) (M.Map String Entities)
                     (M.Map String [Entity])

rename :: [Module] -> [TopDecl]
rename ms = resolveFixities (concatMap renameModule ms)
    where g = Global (M.fromList [(m, defined m tds) | Module m _ _ tds <- ms])
                     (M.fromList [(m, exports g mod) | mod@(Module m _ _ _) <- ms])
                     (M.fromList (concat [members m tds | Module m _ _ tds <- ms]))
          renameModule mod@(Module _ _ _ tds) =
              map (rnTopDecl (Env g (scope g mod) [])) tds

internal :: String -> String -> String
internal "Prelude" x = x
internal m x = m ++ '.' : x

-----------------------------------------------------------------------------
-- entities of modules

defined :: String -> [TopDecl] -> Entities
defined m tds = (map own (nub vs), map own ts)
    where own x = (x, internal m x)
          vs = concat [declBinders d | Decl d <- tds] ++
               [c | DataDecl (_, _, _, cs) <- tds, (c, _) <- cs] ++
               [v | ClassDecl (_, _, _, ds) <- tds, SigDecl (vs, _, _) <- ds, v <- vs]
          ts = [t | DataDecl (_, t, _, _) <- tds] ++ [t | TypeDecl (t, _, _) <- tds] ++
               [c | ClassDecl (_, c, _, _) <- tds]

members :: String -> [TopDecl] -> [(String, [Entity])]
members m tds =
    [(internal m t, [own c | (c, _) <- cs]) | DataDecl (_, t, _, cs) <- tds] ++
    [(internal m c, [own v | SigDecl (vs, _, _) <- ds, v <- vs])
     | ClassDecl (_, c, _, ds) <- tds]
    where own x = (x, internal m x)

membersOf :: Global -> String -> [Entity]
membersOf (Global _ _ ms) t = case M.lookup t ms of
                                Just es -> es
                                Nothing -> []

exportsOf :: Global -> String -> Entities
exportsOf (Global _ es _) m = case M.lookup m es of
                                Just e -> e
                                Nothing -> ([], [])

topLevelsOf :: Global -> String -> Entities
topLevelsOf (Global ds _ _) m = case M.lookup m ds of
                                  Just e -> e
                                  Nothing -> ([], [])

exports :: Global -> Module -> Entities
exports g (Module m Nothing _ _) = topLevelsOf g m
exports g mod@(Module m (Just items) is _) = (concat vs, concat ts)
    where (vs, ts) = unzip (map export items)
          sc = scope g mod
          export (ExportVar v) = ([(unqualified v, i) | i <- resolveAll sc True v], [])
          export (ExportType t ms) =
              (concat [selectMembers ms (membersOf g i) | (_, i) <- tys], tys)
              where tys = [(unqualified t, i) | i <- resolveAll sc False t]
          export (ExportModule m')
              | m' == m = topLevelsOf g m
              | otherwise = (concat vs', concat ts')
              where (vs', ts') = unzip [importEntities g imp
                                        | imp@(Import False m'' _ _) <- is, m'' == m']

selectMembers :: Members -> [Entity] -> [Entity]
selectMembers NoMembers _ = []
selectMembers AllMembers es = es
selectMembers (Members ns) es = [e | e@(n, _) <- es, n `elem` ns]

importEntities :: Global -> Import -> Entities
importEntities g (Import _ m _ spec) =
    case spec of
      ImportAll -> (vs, ts)
      ImportOnly items -> (concatMap selectValues items, concatMap selectTypes items)
      ImportHiding items -> (vs \\ concatMap hiddenValues items,
                             ts \\ concatMap selectTypes items)
    where (vs, ts) = exportsOf g m
          selectValues (ExportVar v) = [e | e@(n, _) <- vs, n == v]
          selectValues (ExportType t ms) =
              [e | (_, i) <- selectTypes (ExportType t ms),
                   e <- selectMembers ms (membersOf g i), e `elem` vs]
          selectValues _ = []
          selectTypes (ExportType t _) = [e | e@(n, _) <- ts, n == t]
          selectTypes _ = []
          -- hiding C also hides a data constructor named C
          hiddenValues (ExportType t ms) = [e | e@(n, _) <- vs, n == t] ++
                                           selectValues (ExportType t ms)
          hiddenValues item = selectValues item

-----------------------------------------------------------------------------
-- scopes

scope :: Global -> Module -> Scope
scope g (Module m _ is _) = Scope m (names ownVs) (names ownTs)
                                  (names impVs) (names impTs)
    where (vs, ts) = topLevelsOf g m
          ownVs = vs ++ qualify m vs
          ownTs = ts ++ qualify m ts
          imports = is ++ [Import False "Prelude" Nothing ImportAll
                          | m /= "Prelude", null [() | Import _ "Prelude" _ _ <- is]]
          (impVss, impTss) = unzip (map scopeOfImport imports)
          impVs = concat impVss
          impTs = concat impTss
          scopeOfImport imp@(Import q m' as _) = (inScope vs', inScope ts')
              where (vs', ts') = importEntities g imp
                    alias = maybe m' id as
                    inScope es = (if q then [] else es) ++ qualify alias es
          qualify a es = [(a ++ '.' : n, i) | (n, i) <- es]
          names es = foldr (\(n, i) -> M.insertWith (++) n [i]) M.empty es

-- All the internal names that a (possibly qualified) name may denote:
-- own names first, then imported ones.
resolveAll :: Scope -> Bool -> String -> [String]
resolveAll (Scope _ ownVs ownTs impVs impTs) value n =
    case find own of
      [] -> find imported
      is -> is
    where (own, imported) = if value then (ownVs, impVs) else (ownTs, impTs)
          find names = case M.lookup n names of
                         Just is -> nub is
                         Nothing -> []

-- A name is resolved to one internal name. Of several candidates, the one
-- that is not a Prelude entity is taken: the Haskell 98 Prelude does not
-- export most of the extra entities that this Prelude has.
resolve :: Global -> Scope -> Bool -> String -> String
resolve g sc value n =
    case resolveAll sc value n of
      [] -> qualifiedByModule
      [i] -> i
      is -> case filter isQualified is of
              [i] -> i
              _ -> error ("ambiguous name " ++ n)
    where -- M.x for a module M that is not imported. The desugaring refers to
          -- Prelude.x, which is x if the Prelude does not define it (a
          -- built-in).
          qualifiedByModule =
              case splitQName n of
                Just (m, x) -> case lookup x (pick (topLevelsOf g m)) of
                                 Just i -> i
                                 Nothing -> if m == "Prelude" then x else n
                Nothing -> n
          pick (vs, ts) = if value then vs else ts

isQualified :: String -> Bool
isQualified n = case splitQName n of
                  Just _ -> True
                  Nothing -> False

-----------------------------------------------------------------------------
-- renaming

-- The last field holds the local variables in scope.
data Env = Env Global Scope [String]

value :: Env -> String -> String
value (Env g sc ls) v | v `elem` ls = v
                      | otherwise = resolve g sc True v

typeName :: Env -> String -> String
typeName (Env g sc _) t = resolve g sc False t

-- The internal name of an entity defined at the top level of this module.
own :: Env -> String -> String
own (Env _ (Scope m _ _ _ _) _) x = internal m x

bind :: Env -> [String] -> Env
bind (Env g sc ls) vs = Env g sc (vs ++ ls)

rnTopDecl :: Env -> TopDecl -> TopDecl
rnTopDecl env (Decl d) = Decl (rnTopLevelDecl env d)
rnTopDecl env (DataDecl (ctx, t, vs, cs)) =
    DataDecl (rnContext env ctx, own env t, vs,
              [(own env c, map (rnType env) ts) | (c, ts) <- cs])
rnTopDecl env (TypeDecl (t, vs, ty)) = TypeDecl (own env t, vs, rnType env ty)
rnTopDecl env (ClassDecl (ctx, c, t, ds)) =
    ClassDecl (rnContext env ctx, own env c, rnType env t, map (rnTopLevelDecl env) ds)
rnTopDecl env@(Env g _ _) (InstDecl (ctx, c, t, ds)) =
    InstDecl (rnContext env ctx, c', rnType env t, map method ds)
    where c' = typeName env c
          ms = membersOf g c'
          -- a method binding names a method of the class
          method (VarDecl (v, ps, r)) = rnClause env (maybe v id (lookup v ms)) ps r
          method d = rnLocalDecl env d

rnTopLevelDecl :: Env -> Decl -> Decl
rnTopLevelDecl env (VarDecl (v, ps, r)) = rnClause env (own env v) ps r
rnTopLevelDecl env (PatBind (p, r)) =
    PatBind (mapPatVars (own env) (rnPat env p), rnRhs env r)
rnTopLevelDecl env (SigDecl (vs, ctx, t)) =
    SigDecl (map (own env) vs, rnContext env ctx, rnType env t)
rnTopLevelDecl env (FixDecl (f, os)) = FixDecl (f, map (own env) os)

rnClause :: Env -> String -> [Pat] -> Rhs -> Decl
rnClause env v ps r =
    VarDecl (v, map (rnPat env) ps, rnRhs (bind env (concatMap patVars ps)) r)

rnLocalDecls :: Env -> [Decl] -> (Env, [Decl])
rnLocalDecls env ds = (env', map (rnLocalDecl env') ds)
    where env' = bind env (concatMap declBinders ds)

rnLocalDecl :: Env -> Decl -> Decl
rnLocalDecl env (VarDecl (v, ps, r)) = rnClause env v ps r
rnLocalDecl env (PatBind (p, r)) = PatBind (rnPat env p, rnRhs env r)
rnLocalDecl env (SigDecl (vs, ctx, t)) = SigDecl (vs, rnContext env ctx, rnType env t)
rnLocalDecl env d = d

rnRhs :: Env -> Rhs -> Rhs
rnRhs env (Rhs e ds) = Rhs (rnExpr env' e) ds'
    where (env', ds') = rnLocalDecls env ds
rnRhs env (Guarded gs ds) = Guarded [(rnExpr env' g, rnExpr env' e) | (g, e) <- gs] ds'
    where (env', ds') = rnLocalDecls env ds

rnExpr :: Env -> Expr -> Expr
rnExpr env (Var v) = Var (value env v)
rnExpr env (Con c) = Con (value env c)
rnExpr env (Tuple es) = Tuple (map (rnExpr env) es)
rnExpr env (Ap e1 e2) = Ap (rnExpr env e1) (rnExpr env e2)
rnExpr env (Let ds e) = Let ds' (rnExpr env' e)
    where (env', ds') = rnLocalDecls env ds
rnExpr env (Lambda ps e) =
    Lambda (map (rnPat env) ps) (rnExpr (bind env (concatMap patVars ps)) e)
rnExpr env (ESign e ctx t) = ESign (rnExpr env e) (rnContext env ctx) (rnType env t)
rnExpr env (Case e as) =
    Case (rnExpr env e) [(rnPat env p, rnRhs (bind env (patVars p)) r) | (p, r) <- as]
rnExpr env (Infix items) = Infix (map item items)
    where item (Operand e) = Operand (rnExpr env e)
          item (Operator o) = Operator (value env o)
          item Negation = Negation
rnExpr env e = e

-- Renames the constructors of a pattern; its variables are local.
rnPat :: Env -> Pat -> Pat
rnPat env (PCon c ps) = PCon (value env c) (map (rnPat env) ps)
rnPat env (PTuple ps) = PTuple (map (rnPat env) ps)
rnPat env (AsPat v p) = AsPat v (rnPat env p)
rnPat env (PInfix items) = PInfix (map item items)
    where item (Operand p) = Operand (rnPat env p)
          item (Operator o) = Operator (value env o)
          item Negation = Negation
rnPat env p = p

rnType :: Env -> Type -> Type
rnType env (TyTuple ts) = TyTuple (map (rnType env) ts)
rnType env (TyCon c) = TyCon (typeName env c)
rnType env (TyAp t1 t2) = TyAp (rnType env t1) (rnType env t2)
rnType env t = t

rnContext :: Env -> Context -> Context
rnContext env ctx = [(typeName env c, rnType env t) | (c, t) <- ctx]

-----------------------------------------------------------------------------
-- binders

declBinders :: Decl -> [String]
declBinders (VarDecl (v, _, _)) = [v]
declBinders (PatBind (p, _)) = patVars p
declBinders _ = []

patVars :: Pat -> [String]
patVars (PVar v) = [v]
patVars (PCon _ ps) = concatMap patVars ps
patVars (PTuple ps) = concatMap patVars ps
patVars (AsPat v p) = v : patVars p
patVars (PInfix items) = concat [patVars p | Operand p <- items]
patVars _ = []

mapPatVars :: (String -> String) -> Pat -> Pat
mapPatVars f (PVar v) = PVar (f v)
mapPatVars f (PCon c ps) = PCon c (map (mapPatVars f) ps)
mapPatVars f (PTuple ps) = PTuple (map (mapPatVars f) ps)
mapPatVars f (AsPat v p) = AsPat (f v) (mapPatVars f p)
mapPatVars f (PInfix items) = PInfix (map item items)
    where item (Operand p) = Operand (mapPatVars f p)
          item i = i
mapPatVars f p = p
