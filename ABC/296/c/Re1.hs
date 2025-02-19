import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import Data.List (sort)

getInts :: IO [Int]
getInts = map read . words <$> getLine

binarySearch :: Int -> UArray Int Int -> Bool
binarySearch x arr = go low high
  where
    (low, high) = bounds arr
    go l r
      | l > r     = False
      | otherwise =
          let mid = (l + r) `div` 2
              midVal = arr ! mid
          in case compare x midVal of
               EQ -> True
               LT -> go l (mid - 1)
               GT -> go (mid + 1) r

main :: IO ()
main = do
  [n, x] <- getInts
  as <- sort <$> getInts
  let asArr = listArray (0, n-1) as
  let found = any (\a -> binarySearch (a - x) asArr) as
  putStrLn $ if found then "Yes" else "No"
