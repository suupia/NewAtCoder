import Data.ByteString (count)
-- countAbc [] _ res = res
-- countAbc (x:xs) n res 
--     | n == 0 = if x == 'a' then countAbc xs 1 res else countAbc xs 0 res
--     | n == 1 = if x == 'b' then countAbc xs 2 res else countAbc xs 0 res
--     | n == 2 = if x == 'c' then countAbc xs 0 (res+1) else countAbc xs 0 res
--     | otherwise = countAbc xs 0 res

countAbc [] res = res
countAbc [x] res = res
countAbc [x,y] res = res
countAbc (x:y:z:xs) res 
    | x == 'a' && y == 'b' && z == 'c' = countAbc xs (res+1)
    | otherwise = countAbc (y:z:xs) res

main = do
    n <- readLn :: IO Int
    s <- getLine 
    print $ countAbc s 0 