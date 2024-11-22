main = do
    [n, a] <- map read . words <$> getLine
    print $ (n-1) `div` a + 1  