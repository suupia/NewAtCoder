module Main where

-- main = do
--     n <- read <$> getLine
--     print $ 2 * n

main = read <$> getLine >>= print . (2 *)