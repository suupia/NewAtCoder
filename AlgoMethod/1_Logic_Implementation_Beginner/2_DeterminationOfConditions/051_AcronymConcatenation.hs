import Control.Monad (replicateM)

main = do
    n <- readLn :: IO Int
    ss <- replicateM n getLine
    putStrLn $ map head ss