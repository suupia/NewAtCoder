import Control.Monad (replicateM)

-- main :: IO ()
-- main = do
--     n <- readLn :: IO Int
--     pairs <- replicateM n $ do
--         line <- getLine
--         let [a, b] = map read (words line) :: [Int]
--         return (a, b)
--     let result = sum [a * b | (a, b) <- pairs]
--     print result

main :: IO ()
main = do
    n <- readLn :: IO Int
    pairs <- replicateM n $ do
        [a, b] <- map read . words <$> getLine
        return (a, b)
    let result = sum [a * b | (a, b) <- pairs]
    print result