main = do
    s <- getLine
    putStrLn $ if s == reverse s then "Yes" else "No"