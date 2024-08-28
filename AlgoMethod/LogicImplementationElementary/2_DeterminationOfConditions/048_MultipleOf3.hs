main = do
    n <- readLn :: IO Int
    as <- map read . words <$> getLine
    let as' = filter (\x -> x `mod` 3 == 0) as
    mapM_ print as'  