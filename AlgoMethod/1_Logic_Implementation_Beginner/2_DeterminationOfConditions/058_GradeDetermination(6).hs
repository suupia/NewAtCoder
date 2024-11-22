import Control.Monad (replicateM)

isPass :: Int -> Int -> Bool
isPass a b = case a of
    1 -> b >= 90
    2 -> b >= 80
    3 -> b >= 70
    4 -> b >= 70
    5 -> b >= 70
    _ -> False

-- main :: IO ()
-- main = do
--     n <- readLn :: IO Int
--     xs <- replicateM n $ do
--         [a, b] <- map read . words <$> getLine :: IO [Int]
--         return $ isPass a b
--     print $ length $ filter id xs

main :: IO ()
main = do
    n <- readLn :: IO Int
    print . length . filter id =<< replicateM n ( do
        [a, b] <- map read . words <$> getLine :: IO [Int]
        return $ isPass a b )