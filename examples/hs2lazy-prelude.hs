-- -*- haskell -*-
-- The Prelude of hs2lazy, and the library modules, which re-export entities
-- that this Prelude defines.
--
-- The body of the Prelude, the last module, is indented, so that a program
-- without a module header that follows this file is a module of its own.

module Data.Char (isDigit, isUpper, isLower, isSpace, isAlpha, isAlphaNum,
                  isOctDigit, isHexDigit, digitToInt, toLower, toUpper, ord,
                  chr) where

module Data.List (find, nub, delete, (\\), union, intersect, partition,
                  zip, unzip, any, all, foldr1, foldl1, maximum, minimum,
                  replicate, splitAt, notElem, dropWhile, zip3, words,
                  unwords, (++), head, last, tail, init, null, length, (!!), map,
                  reverse, foldl, foldr, and, or, sum, product, concat,
                  concatMap, iterate, repeat, take, drop, takeWhile, span,
                  break, lines, unlines, elem, lookup, filter, zipWith) where

module Data.Maybe (Maybe(..), maybe, listToMaybe) where

module Control.Monad (Functor(..), Monad(..), MonadPlus(..), mapM, mapM_,
                     sequence, sequence_, (=<<), liftM, liftM2, when, unless,
                     foldM, msum) where

module System.IO (IO, putChar, putStr, putStrLn, print, getContents, interact,
                  Handle, stdin, stdout, stderr, BufferMode(..),
                  hSetBuffering, FilePath, IOMode(..), openFile,
                  hGetContents) where

module System.Environment (getArgs) where

module Prelude where
  infixr 9  .
  infixl 9  !!
  infixr 8  ^, ^^, **
  infixl 7  *, /, `quot`, `rem`, `div`, `mod`
  infixl 6  +, -
  infixr 5  ++
  infix  5  \\
  infix  4  ==, /=, <, <=, >=, >, `elem`, `notElem`
  infixr 3  &&
  infixr 2  ||
  infixl 1  >>, >>=
  infixr 1  =<<
  infixr 0  $, $!, `seq`

  data Maybe a = Nothing | Just a deriving (Eq, Show)
  data Ordering = LT | EQ | GT deriving (Eq, Show)
  data Either a b = Left a | Right b deriving (Eq, Show)

  either :: (a -> c) -> (b -> c) -> Either a b -> c
  either f g (Left x)  = f x
  either f g (Right y) = g y

  class Eq a => Ord a where
      compare              :: a -> a -> Ordering
      (<), (<=), (>=), (>) :: a -> a -> Bool
      max, min             :: a -> a -> a

      compare x y = if x == y then EQ else if x <= y then LT else GT
      x <= y = case compare x y of { GT -> False; _ -> True }
      x <  y = case compare x y of { LT -> True;  _ -> False }
      x >= y = case compare x y of { LT -> False; _ -> True }
      x >  y = case compare x y of { GT -> True;  _ -> False }
      max x y = if x <= y then y else x
      min x y = if x <= y then x else y

  instance Ord Int where
      (<)  = primLtInt
      (<=) = primLeInt
      (>)  = primGtInt
      (>=) = primGeInt
      compare x y = if x == y then EQ else if primLeInt x y then LT else GT

  instance Ord Char where
      c <  d = primLtInt (ord c) (ord d)
      c <= d = primLeInt (ord c) (ord d)
      c >  d = primGtInt (ord c) (ord d)
      c >= d = primGeInt (ord c) (ord d)
      compare c d = compare (ord c) (ord d)

  instance Ord a => Ord [a] where
      compare []     []     = EQ
      compare []     (_:_)  = LT
      compare (_:_)  []     = GT
      compare (x:xs) (y:ys) = case compare x y of
                                EQ -> compare xs ys
                                other -> other

  instance Eq Bool where
      True  == True  = True
      False == False = True
      _     == _     = False

  instance Ord Bool where
      compare x y = compare (fromBool x) (fromBool y)
          where fromBool b = if b then 1 else 0

  instance Eq () where
      () == () = True

  instance Ord () where
      compare () () = EQ

  instance Show () where
      showsPrec _ () = showString "()"

  instance (Eq a, Eq b) => Eq (a, b) where
      (a, b) == (c, d) = a == c && b == d

  instance (Ord a, Ord b) => Ord (a, b) where
      compare (a, b) (c, d) = case compare a c of
                                EQ -> compare b d
                                other -> other

  instance (Eq a, Eq b, Eq c) => Eq (a, b, c) where
      (a, b, c) == (d, e, f) = a == d && b == e && c == f

  instance (Show a, Show b) => Show (a, b) where
      showsPrec _ (a, b) = showChar '(' . shows a . showChar ',' . shows b . showChar ')'

  instance (Show a, Show b, Show c) => Show (a, b, c) where
      showsPrec _ (a, b, c) = showChar '(' . shows a . showChar ',' . shows b .
                              showChar ',' . shows c . showChar ')'

  instance (Show a, Show b, Show c, Show d) => Show (a, b, c, d) where
      showsPrec _ (a, b, c, d) = showChar '(' . shows a . showChar ',' . shows b .
                                 showChar ',' . shows c . showChar ',' . shows d .
                                 showChar ')'

  instance (Show a, Show b, Show c, Show d, Show e) => Show (a, b, c, d, e) where
      showsPrec _ (a, b, c, d, e) = showChar '(' . shows a . showChar ',' . shows b .
                                    showChar ',' . shows c . showChar ',' . shows d .
                                    showChar ',' . shows e . showChar ')'


  type ShowS = String -> String

  class Show a where
      showsPrec :: Int -> a -> ShowS
      show      :: a -> String
      showList  :: [a] -> ShowS

      showsPrec _ x s = show x ++ s
      show x          = showsPrec 0 x ""
      showList        = showListWith shows

  showListWith :: (a -> ShowS) -> [a] -> ShowS
  showListWith showx [] s     = "[]" ++ s
  showListWith showx (x:xs) s = '[' : showx x (showListRest showx xs s)

  showListRest :: (a -> ShowS) -> [a] -> ShowS
  showListRest showx [] s     = ']' : s
  showListRest showx (x:xs) s = ',' : showx x (showListRest showx xs s)

  instance Show a => Show [a] where
      showsPrec _ = showList

  instance Show Char where
      showsPrec _ '\''  = showString "'\\\''"
      showsPrec _ c     = showChar '\'' . showLitChar c . showChar '\''
      showList cs       = showChar '"' . showLitString cs . showChar '"'

  showParen :: Bool -> ShowS -> ShowS
  showParen b p = if b then showChar '(' . p . showChar ')' else p

  instance Show Bool where
      showsPrec _ True  = showString "True"
      showsPrec _ False = showString "False"

  showLitString :: String -> ShowS
  showLitString []         s = s
  showLitString ('"' : cs) s = "\\\"" ++ showLitString cs s
  showLitString (c : cs)   s = showLitChar c (showLitString cs s)

  showLitChar :: Char -> ShowS
  showLitChar c
      | c == '\\'  = showString "\\\\"
      | c == '\n'  = showString "\\n"
      | c == '\t'  = showString "\\t"
      | ord c < 32 || ord c >= 127 = showChar '\\' . shows (ord c)
      | otherwise  = showChar c

  instance Show Int where
      showsPrec p n = if n < 0
                      then showChar '-' . shows (0-n)
                      else let d = chr (ord '0' + mod n 10)
                               m = div n 10
                           in if m == 0
                              then showChar d
                              else showsPrec p m . showChar d

  instance Eq a => Eq [a] where
      (==) [] [] = True
      (==) [] _ = False
      (==) _ [] = False
      (==) (x:xs) (y:ys) = x == y && xs == ys
      (/=) xs ys = not (xs == ys)

  shows :: (Show a) => a -> ShowS
  shows = showsPrec 0

  showChar :: Char -> ShowS
  showChar = (:)

  showString :: String -> ShowS
  showString = (++)


  ($) :: (a -> b) -> a -> b
  ($) f x = f x

  (++) :: [a] -> [a] -> [a]
  (++) [] ys = ys
  (++) (x:xs) ys = x : (xs ++ ys)

  fst :: (a, b) -> a
  fst (a, b) = a

  snd :: (a, b) -> b
  snd (a, b) = b

  map :: (a -> b) -> [a] -> [b]
  map f (x:xs) = f x : map f xs
  map f []     = []

  filter :: (a -> Bool) -> [a] -> [a]
  filter p []     = []
  filter p (x:xs) = if p x
                    then x : filter p xs
                    else filter p xs

  null :: [a] -> Bool
  null [] = True
  null (_:_) = False

  head :: [a] -> a
  head [] = error "head []"
  head (x:xs) = x

  tail :: [a] -> [a]
  tail [] = error "tail []"
  tail (x:xs) = xs

  last :: [a] -> a
  last [x]    =  x
  last (_:xs) =  last xs
  last []     =  error "Prelude.last: empty list"

  init :: [a] -> [a]
  init [x]    = []
  init (x:xs) = x : init xs
  init []     =  error "Prelude.init: empty list"

  length :: [a] -> Int
  length []    = 0
  length (_:l) = 1 + length l

  reverse :: [a] -> [a]
  reverse = foldl (\x y -> y : x) []

  concat :: [[a]] -> [a]
  concat xss = foldr (++) [] xss

  concatMap :: (a -> [b]) -> [a] -> [b]
  concatMap f = concat . map f

  drop :: Int -> [a] -> [a]
  drop 0 xs     = xs
  drop _ []     = []
  drop n (_:xs) = drop (n-1) xs

  isDigit, isUpper, isLower :: Char -> Bool
  isDigit c = let { o = ord c } in o >= ord '0' && o <= ord '9'
  isUpper c = let { o = ord c } in o >= ord 'A' && o <= ord 'Z'
  isLower c = let { o = ord c } in o >= ord 'a' && o <= ord 'z'

  and, or :: [Bool] -> Bool
  and = foldr (&&) True
  or  = foldr (||) False

  foldl :: (a -> b -> a) -> a -> [b] -> a
  foldl f z []     =  z
  foldl f z (x:xs) =  foldl f (f z x) xs

  foldr :: (a -> b -> b) -> b -> [a] -> b
  foldr f z xs = if null xs
                 then z
                 else f (head xs) (foldr f z (tail xs))

  elem :: Eq a => a -> [a] -> Bool
  elem e [] = False
  elem e (x:xs) = e == x || elem e xs

  lookup :: Eq a => a -> [(a, b)] -> Maybe b
  lookup x ((key, val) : ys) = if x == key then Just val else lookup x ys
  lookup x [] = Nothing

  repeat :: a -> [a]
  repeat x = let { xs = x:xs } in xs

  not :: Bool -> Bool
  not True  = False
  not False = True

  zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
  zipWith z (a:as) (b:bs) = z a b : zipWith z as bs
  zipWith _ _ _           = []

  span, break :: (a -> Bool) -> [a] -> ([a],[a])
  span p []         = ([],[])
  span p xs@(x:xs') = if p x
                      then case span p xs' of
                           (ys, zs) -> (x:ys,zs)
                      else ([], xs)
  break p           = span (not . p)

  lines    :: String -> [String]
  lines [] =  []
  lines s  =  case break ((==) '\n') s of
                (l, s') -> l : case s' of
                                 []      -> []
                                 (_:s'') -> lines s''

  unlines          :: [String] -> String
  unlines          =  concatMap (\s -> s ++ "\n")

  listToMaybe            :: [a] -> Maybe a
  listToMaybe []         =  Nothing
  listToMaybe (a:_)      =  Just a

  find                    :: (a -> Bool) -> [a] -> Maybe a
  find p                  =  listToMaybe . filter p

  zip :: [a] -> [b] -> [(a, b)]
  zip = zipWith (\a b -> (a, b))

  unzip :: [(a, b)] -> ([a], [b])
  unzip ps = (map fst ps, map snd ps)

  any, all :: (a -> Bool) -> [a] -> Bool
  any p = or . map p
  all p = and . map p

  foldr1 :: (a -> a -> a) -> [a] -> a
  foldr1 f [x]    = x
  foldr1 f (x:xs) = f x (foldr1 f xs)
  foldr1 _ []     = error "Prelude.foldr1: empty list"

  foldl1 :: (a -> a -> a) -> [a] -> a
  foldl1 f (x:xs) = foldl f x xs
  foldl1 _ []     = error "Prelude.foldl1: empty list"

  maximum, minimum :: Ord a => [a] -> a
  maximum = foldl1 max
  minimum = foldl1 min

  replicate :: Int -> a -> [a]
  replicate n x = take n (repeat x)

  splitAt :: Int -> [a] -> ([a], [a])
  splitAt n xs = (take n xs, drop n xs)

  even, odd :: Int -> Bool
  even n = mod n 2 == 0
  odd n  = not (even n)

  notElem :: Eq a => a -> [a] -> Bool
  notElem x xs = not (elem x xs)

  (^) :: Int -> Int -> Int
  x ^ 0 = 1
  x ^ n = x * x ^ (n - 1)

  dropWhile :: (a -> Bool) -> [a] -> [a]
  dropWhile p []     = []
  dropWhile p (x:xs) = if p x then dropWhile p xs else x : xs

  curry :: ((a, b) -> c) -> a -> b -> c
  curry f x y = f (x, y)

  uncurry :: (a -> b -> c) -> (a, b) -> c
  uncurry f (x, y) = f x y

  zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
  zip3 (a:as) (b:bs) (c:cs) = (a, b, c) : zip3 as bs cs
  zip3 _      _      _      = []

  words :: String -> [String]
  words s = case dropWhile isSpace s of
              "" -> []
              s' -> case break isSpace s' of
                      (w, s'') -> w : words s''

  unwords :: [String] -> String
  unwords [] = ""
  unwords ws = foldr1 (\w s -> w ++ ' ' : s) ws


  -- Data.Char

  isSpace, isAlpha, isAlphaNum, isOctDigit, isHexDigit :: Char -> Bool
  isSpace c    = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v'
  isAlpha c    = isUpper c || isLower c
  isAlphaNum c = isAlpha c || isDigit c
  isOctDigit c = c >= '0' && c <= '7'
  isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

  digitToInt :: Char -> Int
  digitToInt c
      | isDigit c            = ord c - ord '0'
      | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
      | c >= 'A' && c <= 'F' = ord c - ord 'A' + 10
      | otherwise            = error "Char.digitToInt: not a digit"

  toLower, toUpper :: Char -> Char
  toLower c = if isUpper c then chr (ord c + 32) else c
  toUpper c = if isLower c then chr (ord c - 32) else c

  -- Data.List

  nub :: Eq a => [a] -> [a]
  nub []     = []
  nub (x:xs) = x : nub (filter (/= x) xs)

  delete :: Eq a => a -> [a] -> [a]
  delete x []     = []
  delete x (y:ys) = if x == y then ys else y : delete x ys

  (\\) :: Eq a => [a] -> [a] -> [a]
  (\\) = foldl (flip delete)

  union :: Eq a => [a] -> [a] -> [a]
  union xs ys = xs ++ foldl (flip delete) (nub ys) xs

  intersect :: Eq a => [a] -> [a] -> [a]
  intersect xs ys = [x | x <- xs, x `elem` ys]

  partition :: (a -> Bool) -> [a] -> ([a], [a])
  partition p xs = (filter p xs, filter (not . p) xs)


  maybe :: b -> (a -> b) -> Maybe a -> b
  maybe n f Nothing  = n
  maybe n f (Just x) = f x

  otherwise :: Bool
  otherwise = True

  negate :: Int -> Int
  negate n = 0 - n

  subtract :: Int -> Int -> Int
  subtract x y = y - x

  sum, product :: [Int] -> Int
  sum = foldl (+) 0
  product = foldl (*) 1

  take :: Int -> [a] -> [a]
  take 0 _      = []
  take _ []     = []
  take n (x:xs) = x : take (n-1) xs

  (!!) :: [a] -> Int -> a
  (!!) (x:_)  0 = x
  (!!) (_:xs) n = xs !! (n-1)
  (!!) []     _ = error "Prelude.!!: index too large"

  takeWhile :: (a -> Bool) -> [a] -> [a]
  takeWhile p []     = []
  takeWhile p (x:xs) = if p x then x : takeWhile p xs else []

  iterate :: (a -> a) -> a -> [a]
  iterate f x = x : iterate f (f x)

  class Enum a where
      toEnum         :: Int -> a
      fromEnum       :: a -> Int
      enumFrom       :: a -> [a]
      enumFromThen   :: a -> a -> [a]
      enumFromTo     :: a -> a -> [a]
      enumFromThenTo :: a -> a -> a -> [a]

      enumFrom x             = map toEnum (enumFrom (fromEnum x))
      enumFromThen x y       = map toEnum (enumFromThen (fromEnum x) (fromEnum y))
      enumFromTo x y         = map toEnum (enumFromTo (fromEnum x) (fromEnum y))
      enumFromThenTo x y z   = map toEnum (enumFromThenTo (fromEnum x) (fromEnum y)
                                                          (fromEnum z))

  -- Written so that no subtraction goes below zero, since Int is a natural
  -- number in Lazy K.
  instance Enum Int where
      toEnum n   = n
      fromEnum n = n
      enumFrom n = n : enumFrom (n + 1)
      enumFromThen n m = n : enumFromThen m (m + m - n)
      enumFromTo n m = if n > m then [] else n : enumFromTo (n + 1) m
      enumFromThenTo n n' m
          = if n' >= n
            then takeWhile (<= m) (iterate (+ (n' - n)) n)
            else let d = n - n'
                     down x = if x < m then []
                              else x : (if x >= m + d then down (x - d) else [])
                 in down n

  instance Enum Char where
      toEnum   = chr
      fromEnum = ord


  data Stream = Stream Char Stream

  eof = chr 256

  fromStream :: Stream -> String
  fromStream (Stream c cs) = if 256 <= ord c then [] else c : fromStream cs

  toStream :: String -> Stream
  toStream [] = Stream eof (toStream [])
  toStream (c:cs) = Stream c (toStream cs)

  id :: a -> a
  id x = x

  const :: a -> b -> a
  const x _ = x

  flip :: (a -> b -> c) -> b -> a -> c
  flip f x y = f y x

  -- Monads

  class Functor f where
      fmap :: (a -> b) -> f a -> f b

  class Functor f => Applicative f where
      pure  :: a -> f a
      (<*>) :: f (a -> b) -> f a -> f b

  class Applicative m => Monad m where
      (>>=)  :: m a -> (a -> m b) -> m b
      (>>)   :: m a -> m b -> m b
      return :: a -> m a

      m >> k = m >>= \_ -> k
      return = pure

  class Monad m => MonadFail m where
      fail :: String -> m a

  class Monad m => MonadPlus m where
      mzero :: m a
      mplus :: m a -> m a -> m a

  instance Functor Maybe where
      fmap f Nothing  = Nothing
      fmap f (Just x) = Just (f x)

  instance Applicative Maybe where
      pure = Just
      Just f  <*> m = fmap f m
      Nothing <*> _ = Nothing

  instance Monad Maybe where
      Just x  >>= k = k x
      Nothing >>= _ = Nothing

  instance MonadFail Maybe where
      fail _ = Nothing

  instance MonadPlus Maybe where
      mzero = Nothing
      mplus Nothing ys = ys
      mplus xs      _  = xs

  instance Functor [] where
      fmap = map

  instance Applicative [] where
      pure x    = [x]
      fs <*> xs = concatMap (\f -> map f xs) fs

  instance Monad [] where
      xs >>= f = concatMap f xs

  instance MonadFail [] where
      fail _ = []

  instance MonadPlus [] where
      mzero = []
      mplus = (++)

  mapM :: Monad m => (a -> m b) -> [a] -> m [b]
  mapM f as = sequence (map f as)

  mapM_ :: Monad m => (a -> m b) -> [a] -> m ()
  mapM_ f as = sequence_ (map f as)

  sequence :: Monad m => [m a] -> m [a]
  sequence = foldr mcons (return [])
      where mcons p q = p >>= \x -> q >>= \y -> return (x : y)

  sequence_ :: Monad m => [m a] -> m ()
  sequence_ = foldr (>>) (return ())

  (=<<) :: Monad m => (a -> m b) -> m a -> m b
  f =<< x = x >>= f

  liftM :: Monad m => (a -> b) -> m a -> m b
  liftM f m = m >>= \x -> return (f x)

  liftM2 :: Monad m => (a -> b -> c) -> m a -> m b -> m c
  liftM2 f m1 m2 = m1 >>= \x -> m2 >>= \y -> return (f x y)

  when :: Monad m => Bool -> m () -> m ()
  when p s = if p then s else return ()

  unless :: Monad m => Bool -> m () -> m ()
  unless p s = if p then return () else s

  foldM :: Monad m => (a -> b -> m a) -> a -> [b] -> m a
  foldM f a []     = return a
  foldM f a (x:xs) = f a x >>= \y -> foldM f y xs

  msum :: MonadPlus m => [m a] -> m a
  msum = foldr mplus mzero

  -- Input and output. An action takes a continuation and the input, and
  -- returns the output. The continuation takes the result and the rest of
  -- the input. The program is runIO main.

  data IO a = IO ((a -> Stream -> Stream) -> Stream -> Stream)

  runIO :: IO () -> Stream -> Stream
  runIO (IO m) = m (\_ _ -> toStream [])

  instance Functor IO where
      fmap f m = m >>= \x -> return (f x)

  instance Applicative IO where
      pure x    = IO (\k -> k x)
      mf <*> mx = mf >>= \f -> mx >>= \x -> return (f x)

  instance Monad IO where
      IO m >>= f = IO (\k -> m (\x -> case f x of IO m' -> m' k))

  instance MonadFail IO where
      fail s = error s

  putChar :: Char -> IO ()
  putChar c = IO (\k inp -> Stream c (k () inp))

  putStr :: String -> IO ()
  putStr s = IO (\k inp -> foldr Stream (k () inp) s)

  putStrLn :: String -> IO ()
  putStrLn s = putStr (s ++ "\n")

  print :: Show a => a -> IO ()
  print x = putStrLn (show x)

  -- The rest of the input is at its end.
  getContents :: IO String
  getContents = IO (\k inp -> k (fromStream inp) (toStream []))

  interact :: (String -> String) -> IO ()
  interact f = getContents >>= \s -> putStr (f s)

  data Handle = Handle Int

  stdin, stdout, stderr :: Handle
  stdin  = Handle 0
  stdout = Handle 1
  stderr = Handle 2

  data BufferMode = NoBuffering | LineBuffering | BlockBuffering (Maybe Int)

  hSetBuffering :: Handle -> BufferMode -> IO ()
  hSetBuffering _ _ = return ()

  type FilePath = String

  data IOMode = ReadMode | WriteMode | AppendMode | ReadWriteMode

  -- Only the standard input can be read.
  openFile :: FilePath -> IOMode -> IO Handle
  openFile _ _ = error "openFile is not supported"

  hGetContents :: Handle -> IO String
  hGetContents _ = getContents

  -- A program has no arguments.
  getArgs :: IO [String]
  getArgs = return []
