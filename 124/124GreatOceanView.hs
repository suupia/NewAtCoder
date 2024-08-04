import Control.Monad

main = do
    getLine
    list <- map read . words <$> getLine :: IO [Int]
    print $ result list (head list) 0

result [] maxh count = count
result (x:xs) maxh count = if x >= maxh
                           then result xs x (count+1)
                           else result xs maxh count