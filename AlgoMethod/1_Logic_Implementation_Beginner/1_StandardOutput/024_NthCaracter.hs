main = do
    s <- getLine
    n <- readLn :: IO Int
    putChar $ s !! (n - 1)