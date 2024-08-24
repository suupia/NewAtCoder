main = do
    s <- getLine
    putStrLn $ if length s <= 6 then "dangerous" else "safe"