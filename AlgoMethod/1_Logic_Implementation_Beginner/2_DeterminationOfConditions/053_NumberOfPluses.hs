main :: IO ()
main = do
    [n, m] <- map read . words <$> getLine :: IO [Int]
    as <- map read . words <$> getLine :: IO [Int]
    bs <- map read . words <$> getLine :: IO [Int]
    putStrLn $ f (length $ filter (>0) as) (length $ filter (>0) bs)
        where f aCount bCount 
                    | aCount > bCount = "A"
                    | aCount < bCount = "B"
                    | otherwise = "same"
    