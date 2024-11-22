main = do
    [a, b, c, d] <- map read . words <$> getLine :: IO [Int]
    print $ (b-a) - (d-c)