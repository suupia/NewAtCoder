main = do
    [n, l, r] <- map read . words <$> getLine
    s <- getLine 
    putStrLn $ [fst x | x <- zip s [0..], let i = snd x, l<=i, i<=r]