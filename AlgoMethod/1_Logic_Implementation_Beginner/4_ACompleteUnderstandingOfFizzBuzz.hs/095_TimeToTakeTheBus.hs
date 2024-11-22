f t a cur = if cur >= a then cur else f t a (cur + t) 

main = do
    [t, a] <- map read . words <$> getLine
    print $ f t a 0 