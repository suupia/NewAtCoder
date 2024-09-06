main = do
    n <- readLn :: IO Int
    as <- map read . words <$> getLine :: IO [Int]
    print $ floor $ fromIntegral (sum as) / fromIntegral n