import Control.Monad

-- main = do
    -- [a,b] <- map read . words <$> getLine
    -- print $ a + b

main = getLine >>= (\ [a, b] -> print $ a + b) . map read . words