module Main where

main = getLine >>= print . (`mod` 5) . read

main' = (read <$> getLine) >>= print . (`mod` 5)

main'' = read <$> getLine >>= print . (`mod` 5)



add :: Num a => a -> a -> a
add x y = x + y

add' :: Int -> Int -> Int
add' x y = x + y

add'' :: Float -> Float -> Float
add'' x y = x + y