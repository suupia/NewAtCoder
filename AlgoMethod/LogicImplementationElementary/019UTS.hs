main = do
    [s, t, u] <- words <$> getLine
    putStrLn $ u ++ t ++ s 