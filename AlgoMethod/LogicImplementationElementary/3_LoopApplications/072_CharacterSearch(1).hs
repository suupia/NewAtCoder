main = do
    n <- readLn :: IO Int
    s <- getLine
    mapM_ (print . snd) $ filter (\(c, i) -> c == 'a') $ zip s [0..]