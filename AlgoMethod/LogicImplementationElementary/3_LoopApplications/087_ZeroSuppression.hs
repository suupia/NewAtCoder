main = do
    s <- getLine
    let f [] = []
        f (x:xs) = if x == '0' then f xs else x:xs
    putStrLn $ f s