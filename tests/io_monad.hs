-- The IO monad: getContents, putStr, print, mapM_, when and do.
import Control.Monad (when)
import System.IO

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    s <- getContents
    let ls = lines s
    putStrLn ("lines: " ++ show (length ls))
    mapM_ (putStrLn . reverse) ls
    when (length ls > 1) (putStr "many\n")
    print [length l | l <- ls]
