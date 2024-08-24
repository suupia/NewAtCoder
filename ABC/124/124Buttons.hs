import Control.Monad

main = do
    [a, b] <- map read . words <$> getLine
    print $ result a b 

result a b = if a == b 
           then  2 * a
           else max a b + max a b -1 