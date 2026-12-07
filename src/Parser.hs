module Parser where
import Control.Monad (liftM)
import ParserLib
import Lexer
import Data.Char (isUpper, isAlphaNum)
import qualified Map as M

data Module = Module String (Maybe [Export]) [Import] [TopDecl]
              deriving Show

-- An entity in an export list or an import list: a variable, a type or a
-- class with its constructors or methods, or (only in exports) a module.
data Export = ExportVar String
            | ExportType String Members
            | ExportModule String
              deriving Show

data Members = NoMembers | AllMembers | Members [String]
               deriving Show

-- import [qualified] M [as A] [[hiding] (...)]
data Import = Import Bool String (Maybe String) ImportSpec
              deriving Show

data ImportSpec = ImportAll | ImportOnly [Export] | ImportHiding [Export]
                  deriving Show

data TopDecl = Decl Decl
             | DataDecl (Context, String, [String], [Constr])
             | TypeDecl (String, [String], Type)
             | ClassDecl (Context, String, Type, [Decl])
             | InstDecl (Context, String, Type, [Decl])
             | DerivDecl (String, [String])   -- a deriving clause (Derive)
               deriving Show

type Constr = (String, [Type])

type Context = [(String, Type)] -- Eq a : [("Eq", TyVar "a")]

data Decl = VarDecl (String, [Pat], Rhs)
          | PatBind (Pat, Rhs)
          | SigDecl ([String], Context, Type)
          | FixDecl (Fixity, [String])
            deriving Show

data Rhs = Rhs Expr [Decl]
         | Guarded [(Expr, Expr)] [Decl]
           deriving Show

data Type = TyTuple [Type]
          | TyVar String
          | TyCon String
          | TyAp Type Type
            deriving Show

data Expr = Var String
          | Con String
          | Tuple [Expr]
          | LitInt Int
          | LitChar String
          | LitStr String
          | Ap Expr Expr
          | Let [Decl] Expr
          | Lambda [Pat] Expr
          | ESign Expr Context Type
          | Case Expr [(Pat, Rhs)]
          | Infix [InfixItem Expr]
            deriving Show

data Pat = PVar String
         | PCon String [Pat]
         | PTuple [Pat]
         | PInt Int
         | PChar String
         | PStr String
         | AsPat String Pat
         | Wildcard
         | PInfix [InfixItem Pat]
           deriving Show

-- An infix expression or pattern is parsed as a flat list of items, and
-- grouped by resolveFixities after all fixity declarations are known.
data InfixItem a = Operand a
                 | Operator String
                 | Negation
                   deriving Show

data Fixity = InfixN Int | InfixL Int | InfixR Int
              deriving Show

-- A qualifier of a list comprehension.
data Qual = QGen Pat Expr
          | QLet [Decl]
          | QGuard Expr

type HsParser a = Parser a

-----------------------------------------------------------------------------
-- declarations

-- The input is a sequence of modules (the files concatenated). A module
-- without a header is Main.
program :: HsParser [Module]
program = many1 module_

module_ :: HsParser Module
module_ = do tokenModule
             m <- conid
             es <- option Nothing (liftM Just (parenList export))
             tokenWhere
             (is, tds) <- liftM (splitBody . concat) (braceList bodyItem)
             return (Module m es is tds)
      <|> do items <- liftM concat (implicitBlock bodyItem)
             if null items then fail "empty module" else return ()
             let (is, tds) = splitBody items
             return (Module "Main" (Just [ExportVar "main"]) is tds)
    where splitBody items = ([i | Left i <- items], [td | Right td <- items])

bodyItem :: HsParser [Either Import TopDecl]
bodyItem = liftM (\i -> [Left i]) impdecl <|> liftM (map Right) topdecls

export :: HsParser Export
export = do { tokenModule; m <- conid; return (ExportModule m) }
     <|> entity

entity :: HsParser Export
entity = liftM ExportVar var
     <|> do t <- conid
            ms <- option NoMembers (parens members)
            return (ExportType t ms)
    where members = do { tokenDotDot; return AllMembers }
                <|> liftM Members (sepBy (var <|> con) tokenComma)

impdecl :: HsParser Import
impdecl = do tokenImport
             q <- option False (do { keyword "qualified"; return True })
             m <- conid
             as <- option Nothing (do { keyword "as"; liftM Just conid })
             spec <- option ImportAll
                         (do { tokenHiding; liftM ImportHiding (parenList entity) }
                          <|> liftM ImportOnly (parenList entity))
             return (Import q m as spec)

topdecls :: HsParser [TopDecl]
topdecls = datadecl <|> newtypedecl
       <|> liftM (:[]) (typedecl <|> classdecl <|> instdecl <|> liftM Decl decl)

datadecl :: HsParser [TopDecl]
datadecl = do tokenData
              (ctx, (c, vs)) <- context_simpletype
              tokenEq
              cs <- constrs
              ds <- deriving_ c
              return (DataDecl (ctx, c, vs, cs) : ds)

newtypedecl :: HsParser [TopDecl]
newtypedecl = do tokenNewtype
                 (ctx, (c, vs)) <- context_simpletype
                 tokenEq
                 cs <- constr
                 ds <- deriving_ c
                 return (DataDecl (ctx, c, vs, [cs]) : ds)

deriving_ :: String -> HsParser [TopDecl]
deriving_ t = option [] (do tokenDeriving
                            cs <- parenList conid <|> liftM (:[]) conid
                            return [DerivDecl (t, cs)])

typedecl :: HsParser TopDecl
typedecl = do tokenType
              (c, vs) <- simpletype
              tokenEq
              t <- type_
              return (TypeDecl (c, vs, t))

classdecl :: HsParser TopDecl
classdecl = do tokenClass
               (ctx, (id, t)) <- qualType scontext test
               decls <- whereList cdecl
               return (ClassDecl (ctx, id, t, decls))
    where test (TyAp (TyCon id) t@(TyVar _)) = return (id, t)
          test x = unexpected (show x)

instdecl :: HsParser TopDecl
instdecl = do tokenInstance
              (ctx, (id, t)) <- qualType scontext pred
              decls <- whereList idecl
              return (InstDecl (ctx, id, t, decls))
    where pred (TyAp (TyCon id) t) = do { t' <- test inst t; return (id, t) }
          pred t = unexpected (show t)
          inst (TyCon _) = True
          inst (TyAp t (TyVar _)) = inst t
          inst (TyTuple []) = True
          inst (TyTuple (TyVar _ : ts)) = inst (TyTuple ts)

decls :: HsParser [Decl]
decls = braceList decl

decl :: HsParser Decl
decl = gendecl
   <|> do (id, pats) <- try (do { l <- funlhs; lookAhead (tokenEq <|> tokenBar); return l })
          r <- rhs
          return (VarDecl (id, pats, r))
   <|> do pat <- opPat
          r <- rhs
          return (PatBind (pat, r))

cdecl :: HsParser Decl
cdecl = gendecl <|> idecl

idecl :: HsParser Decl
idecl = do (id, pats) <- funlhs
           r <- rhs
           return (VarDecl (id, pats, r))

gendecl :: HsParser Decl
gendecl = do vs <- try varsCoco
             (ctx, t) <- context_type
             return (SigDecl (vs, ctx, t))
      <|> do f <- (tokenInfixl >> return InfixL) <|> (tokenInfixr >> return InfixR)
                  <|> (tokenInfix >> return InfixN)
             n <- option 9 litInt
             ops <- sepBy1 op tokenComma
             return (FixDecl (f n, ops))
    where op = varsym <|> consym <|> backquoted (varid <|> conid)

whereList :: HsParser a -> HsParser [a]
whereList p = option [] (do { tokenWhere; braceList p })

varsCoco :: HsParser [String]
varsCoco = do { vs <- vars; tokenCoco; return vs }

rhs :: HsParser Rhs
rhs = do tokenEq
         e <- expr
         ds <- whereDecls
         return (Rhs e ds)
  <|> do gds <- many1 (guard tokenEq)
         ds <- whereDecls
         return (Guarded gds ds)

constrs :: HsParser [Constr]
constrs = sepBy1 constr tokenBar

constr :: HsParser Constr
constr = try (do t1 <- btype
                 op <- consym <|> backquoted conid
                 t2 <- btype
                 return (op, [t1, t2]))
     <|> do id <- con
            ts <- many atype
            return (id, ts)

-----------------------------------------------------------------------------
-- types

context_type :: HsParser (Context, Type)
context_type = qualType context return

context_simpletype :: HsParser (Context, (String, [String]))
context_simpletype = qualType context toSimpletype

qualType :: (Type -> HsParser Context) -> (Type -> HsParser a)
         -> HsParser (Context, a)
qualType toContext toType =
  do t1 <- type_
     do tokenImply
        ctx <- toContext t1
        t2  <- type_
        t   <- toType t2
        return (ctx, t)
      <|> do { t <- toType t1; return ([], t) }


context :: Type -> HsParser Context
context (TyTuple ts) = mapM class_ ts
context t = mapM class_ [t]

scontext :: Type -> HsParser Context
scontext (TyTuple ts) = mapM simpleclass ts
scontext t = mapM simpleclass [t]

class_ :: Type -> HsParser (String, Type)
class_ (TyAp (TyCon cls) t) = if test t then return (cls, t)
                                        else unexpected (show t)
    where test (TyVar _) = True
          test (TyAp l _) = test l
          test _ = False
class_ t = unexpected (show t)

simpleclass :: Type -> HsParser (String, Type)
simpleclass (TyAp (TyCon cls) t@(TyVar var)) = return (cls, t)
simpleclass t = unexpected (show t)

toSimpletype :: Type -> HsParser (String, [String])
toSimpletype (TyCon con) = return (con, [])
toSimpletype (TyAp l (TyVar v)) = do (c, vs) <- toSimpletype l
                                     return (c, vs++[v])
toSimpletype t = unexpected (show t)

simpletype :: HsParser (String, [String])
simpletype = do c <- conid
                vs <- many varid
                return (c, vs)

type_ :: HsParser Type
type_ = chainr1 btype ap
    where ap = do { tokenRArrow; return arrow }

btype :: HsParser Type
btype = chainl1 atype (return TyAp)

atype :: HsParser Type
atype = do tokenLBracket
           do { tokenRBracket; return (TyCon "[]") }
             <|> do { t <- type_; tokenRBracket; return (TyAp (TyCon "[]") t) }
    <|> do ts <- parenList type_
           case ts of
             [t] -> return t
             _   -> return (TyTuple ts)
    <|> qtycon
    <|> tyvar

qtycon :: HsParser Type
qtycon = do { i <- conid; return (TyCon i) }

tyvar :: HsParser Type
tyvar = do { i <- varid; return (TyVar i) }

-----------------------------------------------------------------------------
-- expressions

expr :: HsParser Expr
expr = do e <- opExp
          option e $ do tokenCoco
                        (ctx, t) <- context_type
                        return (ESign e ctx t)

opExp :: HsParser Expr
opExp = liftM (infixItems Infix) (opItems qop (many negation) exp10)
    where negation = do { minus; return Negation }

qop :: HsParser String
qop = qvarop <|> qconop

qvarop :: HsParser String
qvarop = varsym <|> backquoted varid

qconop :: HsParser String
qconop = consym <|> backquoted conid

-- Operands separated by operators, each operand preceded by what prefix
-- parses (negations). An operator is consumed only if an operand follows it,
-- so that a left section (e op) can be recognized.
opItems :: HsParser String -> HsParser [InfixItem a] -> HsParser a
        -> HsParser [InfixItem a]
opItems op prefix operand =
    do x <- item
       xs <- many (try (do { o <- op; y <- item; return (Operator o : y) }))
       return (x ++ concat xs)
    where item = do { ps <- prefix; e <- operand; return (ps ++ [Operand e]) }

infixItems :: ([InfixItem a] -> a) -> [InfixItem a] -> a
infixItems f [Operand e] = e
infixItems f items = f items

exp10 :: HsParser Expr
exp10 = do tokenLambda
           ps <- many1 apat
           tokenRArrow
           e <- expr
           return (Lambda ps e)
    <|> do { tokenLet; ds <- decls; tokenIn; e <- expr; return (Let ds e) }
    <|> do   tokenIf; e1 <- expr
             tokenThen; e2 <- expr
             tokenElse; e3 <- expr
             return (bltinApp "IF" [e1, e2, e3])
    <|> do { tokenCase; e <- expr; tokenOf; a <- alts; return (Case e a) }
    <|> do { tokenDo; ss <- braceList stmt; doExp ss }
    <|> fexp

fexp :: HsParser Expr
fexp = chainl1 aexp (return Ap)

aexp :: HsParser Expr
aexp = do { i <- qvar; return (Var i) }
   <|> do { c <- gcon; return (Con c) }
   <|> do { i <- litInt; return (LitInt i) }
   <|> do { c <- litChar; return (LitChar c) }
   <|> do { s <- litStr; return (LitStr s) }
   <|> do { tokenLParen; parenExp }
   <|> do { tokenLBracket; bracketExp }

-- After "(": a section, a parenthesized expression, or a tuple.
parenExp :: HsParser Expr
parenExp = do { tokenRParen; return (Tuple []) }
       <|> do o <- qopNotMinus
              e <- opExp
              tokenRParen
              return (Lambda [PVar "@sec"] (ap2 (opExpr o) (Var "@sec") e))
       <|> do e <- expr
              do { o <- qop; tokenRParen; return (Ap (opExpr o) e) }
                <|> do es <- many (tokenComma >> expr)
                       tokenRParen
                       return (if null es then e else Tuple (e : es))
    where qopNotMinus = try (do { o <- qop; if o == "-" then fail "" else return o })

-- After "[": a list, an arithmetic sequence, or a list comprehension.
bracketExp :: HsParser Expr
bracketExp = do { tokenRBracket; return (Con "[]") }
         <|> do e1 <- expr
                do { tokenDotDot; enumFrom' "enumFrom" [e1] }
                  <|> do tokenBar
                         qs <- sepBy1 qual tokenComma
                         tokenRBracket
                         return (listComp e1 qs)
                  <|> do tokenComma
                         e2 <- expr
                         do { tokenDotDot; enumFrom' "enumFromThen" [e1, e2] }
                           <|> do es <- many (tokenComma >> expr)
                                  tokenRBracket
                                  return (foldr cons (Con "[]") (e1 : e2 : es))
                  <|> do { tokenRBracket; return (cons e1 (Con "[]")) }
    -- [e1 ..] or [e1 .. e3], after ".."
    where enumFrom' f es = do { tokenRBracket; return (bltinApp ("Prelude." ++ f) es) }
                       <|> do e3 <- expr
                              tokenRBracket
                              return (bltinApp ("Prelude." ++ f ++ "To") (es ++ [e3]))

-- A statement of a do expression is a qualifier (Qual) too.
stmt :: HsParser Qual
stmt = qual

-- The translation of do expressions (Haskell 98 Report, section 3.14).
doExp :: [Qual] -> HsParser Expr
doExp [QGuard e] = return e
doExp (QGuard e : ss) = do { e' <- doExp ss; return (ap2 (Var "Prelude.>>") e e') }
doExp (QGen p@(PVar _) e : ss) =
    do { e' <- doExp ss; return (ap2 (Var "Prelude.>>=") e (Lambda [p] e')) }
doExp (QGen p e : ss) = do e' <- doExp ss
                           return (ap2 (Var "Prelude.>>=") e (ok e'))
    where ok e' = Lambda [PVar "@do"]
                         (Case (Var "@do") [(p, Rhs e' []),
                                            (Wildcard, Rhs (Ap (Var "Prelude.fail") msg) [])])
          msg = LitStr "pattern match failure in do expression"
doExp (QLet ds : ss) = do { e <- doExp ss; return (Let ds e) }
doExp _ = fail "the last statement in a do block must be an expression"

qual :: HsParser Qual
qual = do p <- try (do { p <- pat; tokenLArrow; return p })
          e <- expr
          return (QGen p e)
   <|> do tokenLet
          ds <- decls
          option (QLet ds) (do { tokenIn; e <- expr; return (QGuard (Let ds e)) })
   <|> liftM QGuard expr

-- The translation of list comprehensions (Haskell 98 Report, section 3.11).
listComp :: Expr -> [Qual] -> Expr
listComp e [] = cons e (Con "[]")
listComp e (QGuard b : qs) = bltinApp "IF" [b, listComp e qs, Con "[]"]
listComp e (QLet ds : qs) = Let ds (listComp e qs)
listComp e (QGen p@(PVar _) l : qs) =
    bltinApp "Prelude.concatMap" [Lambda [p] (listComp e qs), l]
listComp e (QGen p l : qs) = bltinApp "Prelude.concatMap" [ok, l]
    where ok = Lambda [PVar "@lc"]
                      (Case (Var "@lc") [(p, Rhs (listComp e qs) []),
                                         (Wildcard, Rhs (Con "[]") [])])

alts :: HsParser [(Pat, Rhs)]
alts = braceList alt

alt :: HsParser (Pat, Rhs)
alt = do{ p <- pat
        ; do tokenRArrow
             e <- expr
             ds <- whereDecls
             return (p, Rhs e ds)
      <|> do gds <- many1 (guard tokenRArrow)
             ds <- whereDecls
             return (p, Guarded gds ds)
        }

whereDecls :: HsParser [Decl]
whereDecls = option [] (do { tokenWhere; decls })

guard :: HsParser Token -> HsParser (Expr, Expr)
guard sep = do tokenBar
               gd <- opExp
               sep
               e <- expr
               return (gd, e)

-----------------------------------------------------------------------------
-- patterns

funlhs :: HsParser (String, [Pat])
funlhs = try (do p1 <- opPat
                 v <- qvarop
                 p2 <- opPat
                 return (v, [p1, p2]))
     <|> try (do (v, ps) <- parens funlhs
                 ps' <- many1 apat
                 return (v, ps ++ ps'))
     <|> do v <- var
            ps <- many apat
            return (v, ps)

pat :: HsParser Pat
pat = opPat

opPat :: HsParser Pat
opPat = liftM (infixItems PInfix) (opItems qconop (return []) pat10)

pat10 :: HsParser Pat
pat10 = do c <- gcon
           ps <- many apat
           return (PCon c ps)
    <|> apat

apat :: HsParser Pat
apat = do v <- var
          option (PVar v) (do { tokenAt; p <- apat; return (AsPat v p) })
   <|> do { c <- gcon; return (PCon c []) }
   <|> do { i <- litInt; return (PInt i) }
   <|> do { c <- litChar; return (PChar c) }
   <|> do { s <- litStr; return (PStr s) }
   <|> do { tokenWildcard; return Wildcard }
   <|> do ps <- parenList pat
          if length ps == 1 then return (head ps) else return (PTuple ps)
   <|> do ps <- bracketList pat
          return (foldr pcons (PCon "[]" []) ps)
   -- <|> ...


-----------------------------------------------------------------------------
-- primitive constructs

gcon :: HsParser String
gcon = qcon

qcon :: HsParser String
qcon = con

con :: HsParser String
con = try (parens consym) <|> conid

qconid :: HsParser String
qconid = conid

conid :: HsParser String
conid = token' test
    where test (TokenConId id) = Just id
          test _               = Nothing

consym :: HsParser String
consym = token' test
    where test (TokenConOp id) = Just id
          test _               = Nothing

vars :: HsParser [String]
vars = sepBy1 var tokenComma

qvar :: HsParser String
qvar = var

var :: HsParser String
var = try (parens varsym) <|> varid

varid :: HsParser String
varid = token' test
    where test (TokenId id) = Just id
          test _            = Nothing

varsym :: HsParser String
varsym = token' test
    where test (TokenOp id) = Just id
          test _            = Nothing

-- A variable name that is special only in some places (qualified, as).
keyword :: String -> HsParser ()
keyword k = token' test
    where test (TokenId id) | id == k = Just ()
          test _ = Nothing

minus :: HsParser ()
minus = token' test
    where test (TokenOp "-") = Just ()
          test _             = Nothing

backquoted :: HsParser String -> HsParser String
backquoted p = try (between tokenBackquote tokenBackquote p)

-----------------------------------------------------------------------------
-- fixity resolution

type FixityEnv = M.Map String Fixity

-- The fixities declared at the top level and in class declarations. Other
-- operators are infixl 9, except ":", which is built-in syntax.
fixityEnv :: [TopDecl] -> FixityEnv
fixityEnv tds = M.fromList ((":", InfixR 5) :
                            [(o, f) | FixDecl (f, os) <- ds, o <- os])
    where ds = [d | Decl d <- tds] ++ concat [ds | ClassDecl (_, _, _, ds) <- tds]

fixity :: FixityEnv -> String -> Fixity
fixity fe o = case M.lookup o fe of
                Just f -> f
                Nothing -> InfixL 9

resolveFixities :: [TopDecl] -> [TopDecl]
resolveFixities tds = map (fixTopDecl (fixityEnv tds)) tds

fixTopDecl :: FixityEnv -> TopDecl -> TopDecl
fixTopDecl fe (Decl d) = Decl (fixDecl fe d)
fixTopDecl fe (ClassDecl (ctx, c, t, ds)) = ClassDecl (ctx, c, t, map (fixDecl fe) ds)
fixTopDecl fe (InstDecl (ctx, c, t, ds)) = InstDecl (ctx, c, t, map (fixDecl fe) ds)
fixTopDecl fe td = td

fixDecl :: FixityEnv -> Decl -> Decl
fixDecl fe (VarDecl (v, ps, r)) = VarDecl (v, map (fixPat fe) ps, fixRhs fe r)
fixDecl fe (PatBind (p, r)) = PatBind (fixPat fe p, fixRhs fe r)
fixDecl fe d = d

fixRhs :: FixityEnv -> Rhs -> Rhs
fixRhs fe (Rhs e ds) = Rhs (fixExpr fe e) (map (fixDecl fe) ds)
fixRhs fe (Guarded gs ds) =
    Guarded [(fixExpr fe g, fixExpr fe e) | (g, e) <- gs] (map (fixDecl fe) ds)

fixExpr :: FixityEnv -> Expr -> Expr
fixExpr fe (Tuple es) = Tuple (map (fixExpr fe) es)
fixExpr fe (Ap e1 e2) = Ap (fixExpr fe e1) (fixExpr fe e2)
fixExpr fe (Let ds e) = Let (map (fixDecl fe) ds) (fixExpr fe e)
fixExpr fe (Lambda ps e) = Lambda (map (fixPat fe) ps) (fixExpr fe e)
fixExpr fe (ESign e ctx t) = ESign (fixExpr fe e) ctx t
fixExpr fe (Case e as) = Case (fixExpr fe e) [(fixPat fe p, fixRhs fe r) | (p, r) <- as]
fixExpr fe (Infix items) = resolveInfix fe (\o -> ap2 (opExpr o))
                                        (Ap (Var "negate")) (fixItems (fixExpr fe) items)
fixExpr fe e = e

fixPat :: FixityEnv -> Pat -> Pat
fixPat fe (PCon c ps) = PCon c (map (fixPat fe) ps)
fixPat fe (PTuple ps) = PTuple (map (fixPat fe) ps)
fixPat fe (AsPat v p) = AsPat v (fixPat fe p)
fixPat fe (PInfix items) = resolveInfix fe (\o l r -> PCon o [l, r])
                                        (error "negative pattern") (fixItems (fixPat fe) items)
fixPat fe p = p

fixItems :: (a -> a) -> [InfixItem a] -> [InfixItem a]
fixItems f items = map item items
    where item (Operand e) = Operand (f e)
          item i = i

-- Groups the items by the fixities of the operators (Haskell 2010 Report,
-- section 10.6). The fixity of the enclosing operator is Nothing at the top.
resolveInfix :: FixityEnv -> (String -> a -> a -> a) -> (a -> a) -> [InfixItem a] -> a
resolveInfix fe op neg items =
    case parseNeg Nothing items of
      Just (e, []) -> e
      _ -> error "ambiguous infix expression"
    where parseNeg f1 (Operand e : rest) = parse1 f1 e rest
          parseNeg f1 (Negation : rest)
              | maybe True (\f -> precedence f < 6) f1 =
                  case parseNeg (Just (InfixL 6)) rest of
                    Just (r, rest') -> parse1 f1 (neg r) rest'
                    Nothing -> Nothing
              | otherwise = Nothing
          parse1 f1 e1 [] = Just (e1, [])
          parse1 f1 e1 items@(Operator o : rest) =
              case maybe GoRight (compareFixity f2) f1 of
                Ambiguous -> Nothing
                GoLeft -> Just (e1, items)
                GoRight -> case parseNeg (Just f2) rest of
                             Just (r, rest') -> parse1 f1 (op o e1 r) rest'
                             Nothing -> Nothing
              where f2 = fixity fe o

data Grouping = Ambiguous | GoLeft | GoRight

-- How e1 op1 e2 op2 e3 groups, given the fixities of op2 and op1.
compareFixity :: Fixity -> Fixity -> Grouping
compareFixity f2 f1
    | prec1 == prec2 && (not (sameAssoc f1 f2) || isNonfix f1) = Ambiguous
    | prec1 > prec2 || (prec1 == prec2 && isLeftfix f1) = GoLeft
    | otherwise = GoRight
    where prec1 = precedence f1
          prec2 = precedence f2

precedence :: Fixity -> Int
precedence (InfixN n) = n
precedence (InfixL n) = n
precedence (InfixR n) = n

sameAssoc :: Fixity -> Fixity -> Bool
sameAssoc (InfixN _) (InfixN _) = True
sameAssoc (InfixL _) (InfixL _) = True
sameAssoc (InfixR _) (InfixR _) = True
sameAssoc _ _ = False

isNonfix :: Fixity -> Bool
isNonfix (InfixN _) = True
isNonfix _ = False

isLeftfix :: Fixity -> Bool
isLeftfix (InfixL _) = True
isLeftfix _ = False

litInt :: HsParser Int
litInt = token' test
    where test (TokenInt i) = Just i
          test _            = Nothing

litChar :: HsParser String
litChar = token' test
    where test (TokenChar i) = Just i
          test _             = Nothing

litStr :: HsParser String
litStr = token' test
    where test (TokenStr i) = Just i
          test _            = Nothing

tokenIf = hsToken TokenIf
tokenThen = hsToken TokenThen
tokenElse = hsToken TokenElse
tokenLet = hsToken TokenLet
tokenIn = hsToken TokenIn
tokenCase = hsToken TokenCase
tokenOf = hsToken TokenOf
tokenDo = hsToken TokenDo
tokenData = hsToken TokenData
tokenType = hsToken TokenType
tokenClass = hsToken TokenClass
tokenInstance = hsToken TokenInstance
tokenWhere = hsToken TokenWhere
tokenImport = hsToken TokenImport
tokenHiding = hsToken TokenHiding
tokenModule = hsToken TokenModule
tokenDeriving = hsToken TokenDeriving
tokenNewtype = hsToken TokenNewtype
tokenInfix = hsToken TokenInfix
tokenInfixl = hsToken TokenInfixl
tokenInfixr = hsToken TokenInfixr

tokenDotDot = hsToken TokenDotDot
tokenCoco = hsToken TokenCoco
tokenEq = hsToken TokenEq
tokenLambda = hsToken TokenLambda
tokenBar = hsToken TokenBar
tokenLArrow = hsToken TokenLArrow
tokenRArrow = hsToken TokenRArrow
tokenAt = hsToken TokenAt
tokenTilde = hsToken TokenTilde
tokenImply = hsToken TokenImply

tokenLParen = hsToken TokenLParen
tokenRParen = hsToken TokenRParen
tokenLBrace = hsToken TokenLBrace
tokenRBrace = hsToken TokenRBrace
tokenLBracket = hsToken TokenLBracket
tokenRBracket = hsToken TokenRBracket
tokenComma = hsToken TokenComma
tokenSemicolon = hsToken TokenSemicolon
tokenWildcard = hsToken TokenWildcard
tokenBackquote = hsToken TokenBackquote

-----------------------------------------------------------------------------
-- utilities

satisfy :: (Token -> Bool) -> HsParser Token
satisfy test = token' (\t -> if test t then Just t else Nothing)

hsToken :: Token -> HsParser Token
hsToken tok = satisfy (== tok)

parens :: HsParser a -> HsParser a
parens = hsBetween tokenLParen tokenRParen

brackets :: HsParser a -> HsParser a
brackets = hsBetween tokenLBracket tokenRBracket

parenList :: HsParser a -> HsParser [a]
parenList p = hsBetween tokenLParen tokenRParen (sepBy p tokenComma)

braceList :: HsParser a -> HsParser [a]
braceList = block

bracketList :: HsParser a -> HsParser [a]
bracketList p = hsBetween tokenLBracket tokenRBracket (sepBy p tokenComma)

hsBetween :: HsParser Token -> HsParser Token -> HsParser a -> HsParser a
hsBetween open close = between open close

test :: Show a => (a -> Bool) -> a -> HsParser a
test f a = if f a then return a else unexpected (show a)

-----------------------------------------------------------------------------
-- expression constructors

arrow :: Type -> Type -> Type
arrow l r = TyAp (TyAp (TyCon "(->)") l) r

opExpr :: String -> Expr
opExpr o = case unqualified o of
             c:_ | c == ':' || isUpper c -> Con o
             _ -> Var o

-- Splits a qualified name into the module name and the name: "M.x", "M.C",
-- "M.+", "A.B.x". Unqualified names start with a lowercase letter or a
-- symbol, or have no dot.
splitQName :: String -> Maybe (String, String)
splitQName s@(c:_)
    | isUpper c = case span isIdChar s of
                    (seg, '.' : rest@(_:_)) ->
                        case splitQName rest of
                          Just (m, n) -> Just (seg ++ '.' : m, n)
                          Nothing -> Just (seg, rest)
                    _ -> Nothing
    where isIdChar c = isAlphaNum c || c == '_' || c == '\''
splitQName _ = Nothing

unqualified :: String -> String
unqualified s = case splitQName s of
                  Just (_, n) -> n
                  Nothing -> s

ap2 :: Expr -> Expr -> Expr -> Expr
ap2 op l r = Ap (Ap op l) r

bltinApp :: String -> [Expr] -> Expr
bltinApp i es = foldl Ap (Var i) es

cons :: Expr -> Expr -> Expr
cons e1 e2 = (Con ":") `Ap` e1 `Ap` e2

pcons :: Pat -> Pat -> Pat
pcons p1 p2 = PCon ":" [p1, p2]

-----------------------------------------------------------------------------
-- runner

parse :: [Lexeme] -> [Module]
parse input = case runParser (do { ms <- program; eof; return ms }) input of
                Left err -> error ("parse error at " ++ show err)
                Right ms -> ms
