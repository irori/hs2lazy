-- Parser combinators over the token stream from Lexer, in the style of
-- Parsec: an alternative is tried only if the previous one failed without
-- consuming input, and `try` undoes the consumption of a failed parser.
-- The parser state runs the layout algorithm (Haskell 98 Report, section
-- 9.3) as tokens are read, so that `block` can close an implicit block when
-- the next token is a parse error (the parse-error(t) rule).
module ParserLib (Parser, ParseError, runParser, (<|>), try, many, many1,
                  skipMany, option, sepBy, sepBy1, chainl1, chainr1, between,
                  lookAhead, unexpected, token', eof, block, implicitBlock) where
import Control.Monad (liftM)
import Lexer

infixr 1 <|>

-- The remaining input, the layout context stack, and the next token with
-- its position and the state after it.
data PState = PState [Lexeme] [Int] (Token, Pos, PState)

state :: [Lexeme] -> [Int] -> PState
state ts ms = PState ts ms (layout ts ms)

-- One step of the layout algorithm L.
layout :: [Lexeme] -> [Int] -> (Token, Pos, PState)
layout ts@(Token t p : ts') ms = explicit t ms
    where explicit TokenLBrace ms = (TokenLBrace, p, state ts' (0:ms))
          explicit TokenRBrace (0:ms') = (TokenRBrace, p, state ts' ms')
          -- an explicit close brace is always a parse error in an implicit
          -- block, so the block is closed
          explicit TokenRBrace (_:ms') = (TokenVRBrace, p, state ts ms')
          explicit t ms = (t, p, state ts' ms)
layout ts@(Indent n : ts') ms@(m:ms')
    | n == m = (TokenSemicolon, posOf ts', state ts' ms)
    | n < m  = (TokenVRBrace, posOf ts', state ts ms')
layout (Indent n : ts') ms = layout ts' ms
layout (Layout n : ts') ms
    | n > enclosing ms = (TokenVLBrace, p, state ts' (n:ms))
    | otherwise = (TokenVLBrace, p, state (Token TokenVRBrace p : Indent n : ts') ms)
    where p = posOf ts'
          enclosing (m:_) = m
          enclosing [] = 0
layout [] (m:ms) | m > 0 = (TokenVRBrace, (0, 0), state [] ms)
layout [] ms = (TokenEOF, (0, 0), state [] ms)

posOf :: [Lexeme] -> Pos
posOf (Token _ p : _) = p
posOf (_ : ts) = posOf ts
posOf [] = (0, 0)

data ParseError = ParseError Pos String

instance Show ParseError where
    show (ParseError (0, 0) msg) = "end of input: " ++ msg
    show (ParseError (l, c) msg) = "line " ++ show l ++ ", column " ++ show c
                                   ++ ": " ++ msg

-- A reply says whether the parser consumed input.
data Reply a = Ok a Bool PState
             | Error Bool ParseError

data Parser a = Parser (PState -> Reply a)

runP :: Parser a -> PState -> Reply a
runP (Parser p) = p

instance Functor Parser where
    fmap f m = m >>= return . f

instance Applicative Parser where
    pure x = Parser (\s -> Ok x False s)
    mf <*> mx = mf >>= \f -> mx >>= return . f

instance Monad Parser where
    m >>= f = Parser (\s -> case runP m s of
                               Ok x c s' -> case runP (f x) s' of
                                              Ok y c' s'' -> Ok y (c || c') s''
                                              Error c' e -> Error (c || c') e
                               Error c e -> Error c e)

instance MonadFail Parser where
    fail msg = Parser (\s -> Error False (ParseError (nextPos s) msg))

nextPos :: PState -> Pos
nextPos (PState _ _ (_, p, _)) = p

runParser :: Parser a -> [Lexeme] -> Either ParseError a
runParser p ts = case runP p (state ts []) of
                   Ok x _ _ -> Right x
                   Error _ e -> Left e

-- Lazy in q: q is often built from the results of earlier parsers.
(<|>) :: Parser a -> Parser a -> Parser a
p <|> q = Parser (\s -> case runP p s of
                          Error False _ -> runP q s
                          r -> r)

try :: Parser a -> Parser a
try p = Parser (\s -> case runP p s of
                          Error _ e -> Error False e
                          r -> r)

lookAhead :: Parser a -> Parser a
lookAhead p = Parser (\s -> case runP p s of
                              Ok x _ _ -> Ok x False s
                              Error _ e -> Error False e)

-- p must consume input when it succeeds.
many :: Parser a -> Parser [a]
many p = Parser (loop [] False)
    where loop xs c s = case runP p s of
                          Ok x c' s' -> loop (x:xs) (c || c') s'
                          Error False _ -> Ok (reverse xs) c s
                          Error True e -> Error True e

many1 :: Parser a -> Parser [a]
many1 p = do { x <- p; xs <- many p; return (x:xs) }

skipMany :: Parser a -> Parser ()
skipMany p = many p >> return ()

option :: a -> Parser a -> Parser a
option x p = p <|> return x

sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sep = option [] (sepBy1 p sep)

sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sep = do { x <- p; xs <- many (sep >> p); return (x:xs) }

chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = do x <- p
                  fys <- many (do { f <- op; y <- p; return (f, y) })
                  return (foldl (\x (f, y) -> f x y) x fys)

chainr1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainr1 p op = do x <- p
                  fys <- many (do { f <- op; y <- p; return (f, y) })
                  return (assoc x fys)
    where assoc x [] = x
          assoc x ((f, y) : fys) = f x (assoc y fys)

between :: Parser open -> Parser close -> Parser a -> Parser a
between open close p = do { open; x <- p; close; return x }

unexpected :: String -> Parser a
unexpected s = fail ("unexpected " ++ s)

token' :: (Token -> Maybe a) -> Parser a
token' test = Parser (\(PState _ _ (t, p, s')) ->
                          case test t of
                            Just x -> Ok x True s'
                            Nothing -> Error False (ParseError p ("unexpected " ++ show t)))

hsToken :: Token -> Parser ()
hsToken tok = token' (\t -> if t == tok then Just () else Nothing)

eof :: Parser ()
eof = hsToken TokenEOF

-- A block of items separated by semicolons, in explicit braces or laid out.
-- Empty items are allowed.
block :: Parser a -> Parser [a]
block p = between (hsToken TokenLBrace) (hsToken TokenRBrace) items
      <|> between (hsToken TokenVLBrace) closeImplicit items
    where items = liftM concat (sepBy (option [] (liftM (:[]) p))
                                      (hsToken TokenSemicolon))

-- A laid-out block that no keyword opens (the body of a module without a
-- header): {n} is inserted before the next token, unless it is "{".
implicitBlock :: Parser a -> Parser [a]
implicitBlock p = Parser (\(PState ts ms _) -> runP (block p) (state (open ts) ms))
    where open ts@(Token TokenLBrace _ : _) = ts
          open ts@(Token _ (_, col) : _) = Layout col : ts
          open (Indent _ : ts) = open ts
          open ts = ts

-- The parse-error(t) rule: if the next token is not the end of the block,
-- the block ends here.
closeImplicit :: Parser ()
closeImplicit = hsToken TokenVRBrace <|> popContext

popContext :: Parser ()
popContext = Parser (\(PState ts ms (t, p, _)) ->
                         case ms of
                           m:ms' | m > 0 -> Ok () False (state ts ms')
                           _ -> Error False (ParseError p ("unexpected " ++ show t)))
