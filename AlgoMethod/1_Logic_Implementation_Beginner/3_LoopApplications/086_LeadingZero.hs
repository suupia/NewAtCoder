main = do
    s <- getLine
    let f xs = if length xs < 10 then f ('0':xs) else xs
    putStrLn $ f s