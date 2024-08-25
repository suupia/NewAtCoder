main = do
    n <- readLn :: IO Int
    putStrLn $ if isOlympics n then "Yes" else "No"
    where
        isOlympics n
            | n == 2020 = False
            | n == 2021 = True
            | n `mod` 4 == 0 = True
            | otherwise = False