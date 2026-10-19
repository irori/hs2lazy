-- Several modules in one input, as hs2lazy reads the files concatenated.
-- Not a single GHC program: to make the .out, split the file at the module
-- headers into one file per module and run Main with runghc.
module Shape (Shape(..), area, Named(..), (<+>)) where

infixl 6 <+>

data Shape = Square Int | Rect Int Int

area :: Shape -> Int
area (Square n) = n * n
area (Rect w h) = w * h

class Named a where
    name :: a -> String

instance Named Shape where
    name (Square _) = "square"
    name (Rect _ _) = "rect"

(<+>) :: Int -> Int -> Int
a <+> b = a * 10 + b

helper :: Int
helper = 1

module Table (Table, empty, insert, lookup) where
import Prelude hiding (lookup)
import qualified Prelude

newtype Table = Table [(Int, String)]

empty :: Table
empty = Table []

insert :: Int -> String -> Table -> Table
insert k v (Table kvs) = Table ((k, v) : kvs)

lookup :: Int -> Table -> String
lookup k (Table kvs) = case Prelude.lookup k kvs of
                         Just v -> v
                         Nothing -> "none"

module Main (main) where
import Shape
import qualified Table as T
import Data.List (find)

helper :: String
helper = "main helper"

data Box = Box Int

instance Named Box where
    name (Box n) = "box" ++ show n

main = putStr (unlines [show (area (Rect 2 3)), name (Square 1), name (Box 2),
                        show (1 <+> 2 * 3), helper,
                        T.lookup 2 (T.insert 2 "two" T.empty), T.lookup 3 T.empty,
                        show (lookup 1 [(1, 5)]), local 4,
                        maybe "no" show (find (> 2) [1, 2, 3, 4])])
    where local area = show (area + 1)
