import Control.Monad

main = do
    s <- getLine
    -- mapM_ putStrLn $ replicate 3 s
    replicateM_ 3 $ putStr s