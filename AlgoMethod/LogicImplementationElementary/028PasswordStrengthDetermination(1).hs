main = do
    s <- getLine
    putStrLn $ if s == "password" then "dangerous" else "safe"