import Control.Monad (replicateM_)

main = do
    n <- readLn :: IO Int
    as <- map read . words <$> getLine
    mapM_ print [a`mod` 10 | a <- as]