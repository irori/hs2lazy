-- Finite maps kept in a balanced tree (AVL), for Haskell 98 code that cannot
-- use Data.Map. Meant to be imported qualified.
module Map (Map, empty, lookup, insert, insertWith, fromList) where
import Prelude hiding (lookup)

data Map k v = Nil | Node Int (Map k v) k v (Map k v)

empty :: Map k v
empty = Nil

lookup :: Ord k => k -> Map k v -> Maybe v
lookup k Nil = Nothing
lookup k (Node _ l k' v r) = case compare k k' of
                                EQ -> Just v
                                LT -> lookup k l
                                GT -> lookup k r

insert :: Ord k => k -> v -> Map k v -> Map k v
insert = insertWith const

-- insertWith f k v m inserts f v old when k is already bound to old.
insertWith :: Ord k => (v -> v -> v) -> k -> v -> Map k v -> Map k v
insertWith f k v Nil = Node 1 Nil k v Nil
insertWith f k v n@(Node h l k' v' r) = case compare k k' of
                                          EQ -> Node h l k (f v v') r
                                          LT -> balance (insertWith f k v l) k' v' r
                                          GT -> balance l k' v' (insertWith f k v r)

-- Later pairs override earlier ones.
fromList :: Ord k => [(k, v)] -> Map k v
fromList = foldl (\m (k, v) -> insert k v m) Nil

height :: Map k v -> Int
height Nil = 0
height (Node h _ _ _ _) = h

node :: Map k v -> k -> v -> Map k v -> Map k v
node l k v r = Node (1 + max (height l) (height r)) l k v r

balance :: Map k v -> k -> v -> Map k v -> Map k v
balance l k v r
    | hl > hr + 1 = case l of
                      Node _ ll lk lv lr
                          | height ll >= height lr -> node ll lk lv (node lr k v r)
                          | otherwise -> rotateLR ll lk lv lr
    | hr > hl + 1 = case r of
                      Node _ rl rk rv rr
                          | height rr >= height rl -> node (node l k v rl) rk rv rr
                          | otherwise -> rotateRL rl rk rv rr
    | otherwise   = node l k v r
    where hl = height l
          hr = height r
          rotateLR ll lk lv (Node _ ml mk mv mr) =
              node (node ll lk lv ml) mk mv (node mr k v r)
          rotateRL (Node _ ml mk mv mr) rk rv rr =
              node (node l k v ml) mk mv (node mr rk rv rr)
