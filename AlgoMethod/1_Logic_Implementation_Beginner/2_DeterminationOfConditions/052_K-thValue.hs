import Control.Monad (replicateM)

main :: IO ()
main = do
    [n, k] <- map read . words <$> getLine :: IO [Int]
    as <- map read . words <$> getLine :: IO [Int]
    print $ as !! k
    