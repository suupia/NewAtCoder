main = do
    n <- readLn :: IO Int
    putStrLn $ grade n

grade n
    | 90 <= n && n <= 100 = "A" 
    | 80 <= n && n < 90 = "B"
    | otherwise = "C"
