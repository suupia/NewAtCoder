import Data.List
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

solve :: Int -> Int -> UArray Int Int -> Bool
solve n x arr
  | x == 0    = True  -- i=j が可能なため、A_i - A_i = 0で必ずYes
  | otherwise = go 0 0
  where
    go i j
      | i >= n || j >= n = False
      | otherwise =
          let diff = arr ! j - arr ! i
          in case compare diff x of
               EQ -> True
               LT -> go i (j+1)  -- 差を大きくしたい (右を進める)
               GT -> go (i+1) j  -- 差を小さくしたい (左を進める)

main :: IO ()
main = do
  [n,x] <- getInts
  as <- sort <$> getInts
  let as' = listArray (0, n-1) as :: UArray Int Int
  putStrLn $ if solve n x as' then "Yes" else "No"
