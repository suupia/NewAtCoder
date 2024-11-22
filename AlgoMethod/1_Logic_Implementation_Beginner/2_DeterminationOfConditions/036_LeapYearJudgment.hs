main = do
    n <- readLn :: IO Int
    putStrLn $ if isLeapYear n then "Yes" else "No"
    where
        isLeapYear n
            | n `mod` 400 == 0 = True
            | n `mod` 100 == 0 = False
            | n `mod` 4 == 0 = True
            | otherwise = False