module SCC (scc) where
import Control.Monad (when)
import qualified Map as M

data SM s a = SM (s -> (a, s))

instance Functor (SM s) where
    fmap f m = m >>= return . f

instance Applicative (SM s) where
    pure k = SM (\s -> (k,s))
    mf <*> mx = mf >>= \f -> mx >>= return . f

instance Monad (SM s) where
    SM c1 >>= fc2 = SM (\s0 -> let (r,s1) = c1 s0; SM c2 = fc2 r in c2 s1)

readSM :: (s -> a) -> SM s a
readSM f = SM (\s -> (f s, s))

updateSM :: (s -> s) -> SM s ()
updateSM f =  SM (\s -> ((), f s))

changeSM :: (s -> (a, s)) -> SM s a
changeSM f = SM (\s -> f s)

runSM :: s -> SM s a -> (a,s)
runSM s0 (SM c) = c s0

type SCC a = SM (Int, M.Map Int Int, [Int], [[Int]]) a

newId :: SCC Int
newId = changeSM (\(i,m,s,r) -> (i+1, (i+1,m,s,r)))

setId :: Int -> Int -> SCC ()
setId v i = updateSM (\(i',m,s,r) -> (i', M.insert v i m, s, r))

idof :: Int -> SCC Int
idof v = readSM (\(i,m,s,r) -> maybe 0 id (M.lookup v m))

push :: Int -> SCC ()
push v = updateSM (\(i,m,s,r) -> (i,m,v:s,r))

putComponents :: Int -> Int -> SCC ()
putComponents n v = updateSM $ \(i,m,s,r) ->
                  let (c, _:s') = break (== v) s
                      r' = (v:c) : r
                      m' = foldr (\u -> M.insert u n) m (v:c)
                  in (i,m',s',r')

adjId :: Int -> M.Map Int [Int] -> Int -> SCC Int
adjId n adj v = do i <- idof v
                   case i of 0 -> visit n adj v
                             i -> return i

visit :: Int -> M.Map Int [Int] -> Int -> SCC Int
visit n adj v = do nodeId <- newId
                   setId v nodeId
                   push v
                   ids <- mapM (adjId n adj) (find v adj)
                   let minId = foldl min nodeId ids
                   when (nodeId == minId) (putComponents n v)
                   return minId

find :: Ord k => k -> M.Map k v -> v
find k m = case M.lookup k m of
           Just v -> v
           Nothing -> error "SCC: cannot occur"

-- scc nodes returns the strongly connected components of the graph whose
-- nodes are (payload, key, keys of the neighbours). A component comes before
-- the components it refers to. Neighbours that are not keys of any node are
-- ignored.
scc :: Ord k => [(a, k, [k])] -> [[a]]
scc nodes = map (map (\i -> find i payloads)) (scc' (length nodes) adj)
    where index = M.fromList (reverse (zip [k | (_, k, _) <- nodes] [0..]))
          adj = M.fromList (zip [0..] [[i | k <- ks, Just i <- [M.lookup k index]]
                                      | (_, _, ks) <- nodes])
          payloads = M.fromList (zip [0..] [a | (a, _, _) <- nodes])

scc' :: Int -> M.Map Int [Int] -> [[Int]]
scc' n adj = r
    where (_, (_,_,_,r)) = runSM (0, M.empty, [], []) sm
          sm = mapM (adjId n adj) (take n [0 ..])
