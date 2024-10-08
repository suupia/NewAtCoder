import Data.List (intercalate, unfoldr)
import Data.Function

cint :: Int -> String
cint x = x & show & reverse & splitBy 3 & intercalate "," & reverse

splitBy :: Int -> [a] -> [[a]]
splitBy n = unfoldr phi
    where
        phi [] = Nothing
        phi cs = Just (splitAt n cs)

main = readLn >>= putStrLn . cint 