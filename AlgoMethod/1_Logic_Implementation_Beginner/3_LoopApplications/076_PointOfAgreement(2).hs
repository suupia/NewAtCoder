main = do
    n <- readLn :: IO Int
    s <- getLine
    t <- getLine
    print $ length $ filter (uncurry almostEqual) $ zip s t
        where almostEqual a b 
                | a == b = True
                | a == '?' || b == '?' = True
                | otherwise = False