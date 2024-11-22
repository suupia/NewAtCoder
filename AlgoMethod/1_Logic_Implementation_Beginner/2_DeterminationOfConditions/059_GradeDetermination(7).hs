import Control.Monad (replicateM_)
grade point 
    | point >= 90 = "S"
    | point >= 80 = "A"
    | point >= 70 = "B"
    | point >= 60 = "C"
    | otherwise = "F"
main = do
    n <- readLn :: IO Int
    replicateM_ n $ do 
        [a, b] <- map read . words <$> getLine :: IO [Int]
        putStrLn $ grade $ max (fromIntegral b) (fromIntegral (a + b) / 2)