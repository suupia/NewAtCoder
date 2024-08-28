-- main = do
--     n <- readLn :: IO Int
--     as <- map read . words <$> getLine :: IO [Int]
--     let as' = zip [0..] as
--     let avg = fromIntegral (sum $ map snd as') / fromIntegral n :: Double
--     mapM_ (print . fst) $ filter ((>= avg) . fromIntegral . snd) as'
    
main :: IO ()
main = do
    n <- readLn :: IO Int
    as <- map read . words <$> getLine :: IO [Int]
    let avg = fromIntegral (sum as) / fromIntegral n :: Double
    mapM_ print [i | (i, a) <- zip [0..] as, fromIntegral a >= avg]