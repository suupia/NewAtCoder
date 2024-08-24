import Control.Monad

main = do
    [a,b] <- map read . words <$> getLine
    print $ result a b

result a b | a >= 13 = b 
           | a >= 6 = b `div` 2
           | otherwise =0  