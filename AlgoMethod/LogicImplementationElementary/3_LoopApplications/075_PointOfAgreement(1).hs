main = do
    n <- readLn :: IO Int
    s <- getLine
    t <- getLine
    print $ length $ filter (uncurry (==)) $ zip s t