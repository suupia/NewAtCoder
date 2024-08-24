import Control.Monad

main = do
    [a, b] <- map read . words <$> getLine
    putStrLn $ result a b 

result a b | b == 0 = "Gold"
           | a == 0 = "Silver"
           | otherwise = "Alloy"