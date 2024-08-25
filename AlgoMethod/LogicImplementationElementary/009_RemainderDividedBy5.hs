module Main where

main = read <$> getLine >>= print . (`mod` 5)