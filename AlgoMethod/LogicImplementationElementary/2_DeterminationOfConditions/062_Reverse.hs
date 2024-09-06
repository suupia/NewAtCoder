main = do
    n <- readLn :: IO Int
    as <- map read . words <$> getLine :: IO [Int]
    mapM_ print $ reverse as