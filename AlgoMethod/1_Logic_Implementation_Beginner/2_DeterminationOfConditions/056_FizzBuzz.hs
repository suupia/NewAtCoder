main = do
    n <- readLn :: IO Int
    mapM_ (putStrLn. fizzbuzz) [1..n]
    where
        fizzbuzz x
            | x `mod` 15 == 0 = "FizzBuzz"
            | x `mod` 3 == 0 = "Fizz"
            | x `mod` 5 == 0 = "Buzz"
            | otherwise = show x