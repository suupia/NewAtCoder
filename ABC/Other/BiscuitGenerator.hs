import Control.Monad

main = do
    [a, b, t] <- map read . words <$> getLine
    print $ totalBiscuit a b t

totalBiscuit a b t = (t `div` a) * b
