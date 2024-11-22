import Control.Monad (replicateM)

main = do
    n <- readLn :: IO Int
    ss <- replicateM n getLine
    print $ sum $ map length ss 