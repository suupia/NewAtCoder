main = do
    [n, l, r] <- map read . words <$> getLine
    let header = [x | x <- [0..n-1], l <= x && x <= r]
    let footer = [x | x <- [0..n-1], x < l || r < x]
    mapM_ print $ header ++ footer