module Lexer (Token(..), Lexeme(..), Pos, lexer, tokenize) where
import Data.Char (isUpper, isLower, isAlpha, isDigit, isOctDigit, isHexDigit,
                  isSpace, digitToInt, chr)

type Pos = (Int, Int)   -- (line, column)

data Token = TokenId String
           | TokenConId String
           | TokenChar String
           | TokenStr String
           | TokenInt Int
           | TokenIf
           | TokenThen
           | TokenElse
           | TokenLet
           | TokenIn
           | TokenCase
           | TokenOf
           | TokenDo
           | TokenData
           | TokenType
           | TokenClass
           | TokenInstance
           | TokenWhere
           | TokenImport
           | TokenHiding
           | TokenModule
           | TokenDeriving
           | TokenNewtype
           | TokenInfix
           | TokenInfixl
           | TokenInfixr

           | TokenDotDot
           | TokenCoco
           | TokenEq
           | TokenLambda
           | TokenBar
           | TokenLArrow
           | TokenRArrow
           | TokenAt
           | TokenTilde
           | TokenImply

           | TokenLParen
           | TokenRParen
           | TokenLBrace
           | TokenRBrace
           | TokenLBracket
           | TokenRBracket
           | TokenComma
           | TokenSemicolon
           | TokenWildcard
           | TokenBackquote

           | TokenOp String
           | TokenConOp String

           -- inserted by the layout algorithm (ParserLib)
           | TokenVLBrace
           | TokenVRBrace
           | TokenEOF
             deriving (Show, Eq)

-- The token stream annotated for the layout algorithm (Haskell 98 Report,
-- section 9.3): Layout n is {n}, Indent n is <n>.
data Lexeme = Token Token Pos
            | Layout Int
            | Indent Int

lexer :: String -> [Lexeme]
lexer = annotate . tokenize

-----------------------------------------------------------------------------
-- tokens

tokenize :: String -> [(Token, Pos)]
tokenize = lexTokens (1, 1)

lexTokens :: Pos -> String -> [(Token, Pos)]
lexTokens p [] = []
lexTokens p s@(c:cs)
    | isSpace c = lexTokens (move p c) cs
    | c == '-' && isLineComment = lexTokens p (dropWhile (/= '\n') s)
    | c == '{' && take 1 cs == "-" = lexTokens' (skipComment 1 (move2 p) (tail cs))
    | otherwise = (tok, p) : lexTokens (moves p (take n s)) (drop n s)
    where isLineComment = all (== '-') sym && length sym >= 2
          sym = takeWhile isSymbol s
          (tok, n) = lexToken p s
          lexTokens' (p', s') = lexTokens p' s'

move :: Pos -> Char -> Pos
move (l, c) '\n' = (l + 1, 1)
move (l, c) '\t' = (l, c + 8 - (c - 1) `mod` 8)
move (l, c) _    = (l, c + 1)

moves :: Pos -> String -> Pos
moves = foldl move

move2 :: Pos -> Pos
move2 (l, c) = (l, c + 2)

-- The opening "{-" is already consumed.
skipComment :: Int -> Pos -> String -> (Pos, String)
skipComment 0 p s = (p, s)
skipComment n p ('-':'}':s) = skipComment (n - 1) (move2 p) s
skipComment n p ('{':'-':s) = skipComment (n + 1) (move2 p) s
skipComment n p (c:s) = skipComment n (move p c) s
skipComment n p [] = lexError p "unterminated comment"

lexError :: Pos -> String -> a
lexError (l, c) msg = error ("lexical error at line " ++ show l ++ ", column "
                             ++ show c ++ ": " ++ msg)

-- Returns a token at the head of the input and its length in characters.
lexToken :: Pos -> String -> (Token, Int)
lexToken p s@(c:cs)
    | c `elem` "(),;[]{}`" = (special c, 1)
    | isDigit c = lexNumber s
    | c == '\'' = lexChar p cs
    | c == '"' = case lexString p cs of (v, n) -> (TokenStr v, n + 1)
    | isUpper c = lexConName s
    | isAlpha c || c == '_' = let name = takeWhile isIdChar s
                              in (ident name, length name)
    | isSymbol c = let name = takeWhile isSymbol s
                   in (symbol name, length name)
    | otherwise = lexError p ("unexpected character " ++ show c)

isIdChar :: Char -> Bool
isIdChar c = isAlpha c || isDigit c || c == '_' || c == '\''

isSymbol :: Char -> Bool
isSymbol c = c `elem` "!#$%&*+./<=>?@\\^|-~:"

special :: Char -> Token
special '(' = TokenLParen
special ')' = TokenRParen
special '{' = TokenLBrace
special '}' = TokenRBrace
special '[' = TokenLBracket
special ']' = TokenRBracket
special ',' = TokenComma
special ';' = TokenSemicolon
special '`' = TokenBackquote

ident :: String -> Token
ident "_"    = TokenWildcard
ident "if"   = TokenIf
ident "then" = TokenThen
ident "else" = TokenElse
ident "let"  = TokenLet
ident "in"   = TokenIn
ident "case" = TokenCase
ident "of"   = TokenOf
ident "do"   = TokenDo
ident "data" = TokenData
ident "type" = TokenType
ident "class" = TokenClass
ident "instance" = TokenInstance
ident "where" = TokenWhere
ident "import" = TokenImport
ident "hiding" = TokenHiding
ident "module" = TokenModule
ident "deriving" = TokenDeriving
ident "newtype" = TokenNewtype
ident "infix" = TokenInfix
ident "infixl" = TokenInfixl
ident "infixr" = TokenInfixr
ident s@(c:_)
    | isUpper c = TokenConId s
    | otherwise = TokenId s

symbol :: String -> Token
symbol ".." = TokenDotDot
symbol "::" = TokenCoco
symbol "="  = TokenEq
symbol "\\" = TokenLambda
symbol "|"  = TokenBar
symbol "<-" = TokenLArrow
symbol "->" = TokenRArrow
symbol "@"  = TokenAt
symbol "~"  = TokenTilde
symbol "=>" = TokenImply
symbol s@(':':_) = TokenConOp s
symbol s = TokenOp s

-- A constructor or module name, or a qualified name (M.x, M.C, M.+, M.:+),
-- which is a token of the same kind as the unqualified name, whose string
-- includes the qualifier.
lexConName :: String -> (Token, Int)
lexConName s = case drop (length name) s of
                 '.' : s'@(c:_)
                     | isUpper c -> qualify (lexConName s')
                     | isLower c || c == '_' -> let n = takeWhile isIdChar s'
                                                in qualify (ident n, length n)
                     | isSymbol c -> let o = takeWhile isSymbol s'
                                     in qualify (symbol o, length o)
                 _ -> plain
    where name = takeWhile isIdChar s
          plain = (TokenConId name, length name)
          qualify (TokenId x, n) = (TokenId (name ++ '.' : x), length name + 1 + n)
          qualify (TokenConId x, n) = (TokenConId (name ++ '.' : x), length name + 1 + n)
          qualify (TokenOp x, n) = (TokenOp (name ++ '.' : x), length name + 1 + n)
          qualify (TokenConOp x, n) = (TokenConOp (name ++ '.' : x), length name + 1 + n)
          qualify _ = plain     -- a reserved word or operator follows the dot

lexNumber :: String -> (Token, Int)
lexNumber ('0':x:s)
    | (x == 'o' || x == 'O') && not (null oct) = (TokenInt (digits 8 oct), length oct + 2)
    | (x == 'x' || x == 'X') && not (null hex) = (TokenInt (digits 16 hex), length hex + 2)
    where oct = takeWhile isOctDigit s
          hex = takeWhile isHexDigit s
lexNumber s = (TokenInt (digits 10 ds), length ds)
    where ds = takeWhile isDigit s

digits :: Int -> String -> Int
digits base = foldl (\n d -> n * base + digitToInt d) 0

-- The opening quote is already consumed.
lexChar :: Pos -> String -> (Token, Int)
lexChar p ('\\':s) = case escape p s of
                       (c, n) | take 1 (drop n s) == "'" -> (TokenChar [c], n + 3)
                       _ -> lexError p "bad character literal"
lexChar p (c:'\'':_) = (TokenChar [c], 3)
lexChar p _ = lexError p "bad character literal"

-- Returns the value of a string literal and its length through the closing
-- quote; the opening quote is already consumed.
lexString :: Pos -> String -> (String, Int)
lexString p ('"':_) = ("", 1)
lexString p ('\\':'&':s) = case lexString p s of (v, n) -> (v, n + 2)
lexString p ('\\':s@(c:_))
    | isSpace c = case span isSpace s of
                    (ws, '\\':s') -> case lexString p s' of
                                       (v, n) -> (v, n + length ws + 2)
                    _ -> lexError p "bad string gap"
    | otherwise = case escape p s of
                    (c', k) -> case lexString p (drop k s) of
                                 (v, n) -> (c' : v, n + k + 1)
lexString p (c:s)
    | c /= '\n' = case lexString p s of (v, n) -> (c : v, n + 1)
lexString p _ = lexError p "unterminated string literal"

-- Decodes an escape sequence after a backslash; returns the character and the
-- number of characters it takes.
escape :: Pos -> String -> (Char, Int)
escape p s@(c:cs)
    | isDigit c = let ds = takeWhile isDigit s in (chr (digits 10 ds), length ds)
    | c == 'o' && not (null oct) = (chr (digits 8 oct), length oct + 1)
    | c == 'x' && not (null hex) = (chr (digits 16 hex), length hex + 1)
    | otherwise = case lookup c charEscapes of
                    Just e -> (e, 1)
                    Nothing -> lexError p ("bad escape \\" ++ [c])
    where oct = takeWhile isOctDigit cs
          hex = takeWhile isHexDigit cs
escape p [] = lexError p "bad escape"

charEscapes :: [(Char, Char)]
charEscapes = [('a', '\a'), ('b', '\b'), ('f', '\f'), ('n', '\n'), ('r', '\r'),
               ('t', '\t'), ('v', '\v'), ('\\', '\\'), ('"', '"'), ('\'', '\'')]

-----------------------------------------------------------------------------
-- layout annotations

-- The input is a sequence of modules, so {n} is not put at the beginning:
-- the parser opens the body of a module without a header (ParserLib.implicitBlock).
annotate :: [(Token, Pos)] -> [Lexeme]
annotate tps = annotate1 0 tps

annotate1 :: Int -> [(Token, Pos)] -> [Lexeme]
annotate1 line [] = []
annotate1 line ((tok, p@(ln, col)) : tps)
    | line < ln = Indent col : rest
    | otherwise = rest
    where rest = Token tok p : (next tok) ln tps
          next TokenLet = annotate2
          next TokenWhere = annotate2
          next TokenOf = annotate2
          next TokenDo = annotate2
          next _ = annotate1

annotate2 :: Int -> [(Token, Pos)] -> [Lexeme]
annotate2 line [] = [Layout 0]
annotate2 line tps@((TokenLBrace, _):_) = annotate1 line tps
annotate2 line tps@((_, (ln, col)):_) = Layout col : annotate1 ln tps
