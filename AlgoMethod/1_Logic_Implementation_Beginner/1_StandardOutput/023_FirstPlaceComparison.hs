main = do
    [a, b] <- map read . words <$> getLine
    print $ if a `mod` 10 > b `mod` 10 then b else a