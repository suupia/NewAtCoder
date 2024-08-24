
main = do
    [mMax, dMax] <- map read . words <$> getLine
    [y,m,d] <- map read . words <$> getLine

    putStrLn $ result y m d mMax dMax



result :: Int -> Int -> Int -> Int -> Int -> String
result y m d mMax dMax
    | d + 1 <= dMax = show y ++ " " ++ show m ++ " " ++ show (d + 1)
    | m + 1 <= mMax = show y ++ " " ++ show (m + 1) ++ " " ++ show 1
    | otherwise = show (y + 1) ++ " " ++ show 1 ++ " " ++ show 1
