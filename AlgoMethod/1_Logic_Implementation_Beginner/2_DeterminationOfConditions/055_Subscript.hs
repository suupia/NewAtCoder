import Control.Monad (replicateM_)
main :: IO ()
main = do
    [n, q] <- map read . words <$> getLine :: IO [Int]
    as <- map read . words <$> getLine :: IO [Int]
    replicateM_ q $ do
        k <- readLn :: IO Int
        print $ as !! k