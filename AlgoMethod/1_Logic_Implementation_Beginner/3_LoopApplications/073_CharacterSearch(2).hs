main = do
    n <- readLn :: IO Int
    s <- getLine
    print $ snd $ head $ filter (\(c, i) -> c == 'a') $ zip s [0..]