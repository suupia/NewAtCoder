main = do
    [s, t] <- words <$> getLine
    putStrLn $ if s == t then "Yes" else "No"