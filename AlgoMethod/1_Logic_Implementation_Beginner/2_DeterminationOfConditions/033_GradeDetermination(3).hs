main = do
    [n, m] <- map read . words <$> getLine
    putStrLn $ if n >= 70 && m >= 70 && n + m >= 160 then "Yes" else "No"