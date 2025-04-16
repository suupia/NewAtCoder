import Data.Array.IArray ((!))
import Data.Array.Unboxed (UArray, array)

solve :: Int -> Int
solve k
  | k `mod` 9 /= 0 = 0
  | otherwise = dp ! k
  where
    modNum = 10 ^ 9 + 7
    dp :: UArray Int Int
    dp = array (0, k) [(i, calc i) | i <- [0 .. k]]
    calc :: Int -> Int
    calc 0 = 1
    calc i = sum [dp ! (i - d) | d <- [1 .. 9], i - d >= 0] `mod` modNum

main :: IO ()
main = interact $ show . solve . read
