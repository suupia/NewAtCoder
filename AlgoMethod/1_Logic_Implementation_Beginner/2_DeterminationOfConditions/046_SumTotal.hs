main = do
    n <- readLn :: IO Int
    as <- map read.words <$> getLine
    print $ sum as