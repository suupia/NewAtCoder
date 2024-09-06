main = do
    n <- readLn :: IO Int
    s <- getLine
    print $ length $ filter (\(c, i) -> c == 'a') $ zip s [0..]