import Control.Monad (replicateM)
import Data.Int (Int64)
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.Array.Unboxed
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

solve :: Int -> Int -> [(Int, Int)] -> Int64
solve n m pairs =
  let
    cntArr :: UArray Int Int64
    cntArr = accumArray (+) 0 (0, n - 1)
      [ ((a + b) `mod` n, 1) | (a, b) <- pairs ]

    total :: Int64
    total = fromIntegral m * fromIntegral (m - 1) `div` 2

    subtractParallel :: Int64
    subtractParallel = foldl' (\acc x -> acc + x * (x - 1) `div` 2) 0 (elems cntArr)
  in
    total - subtractParallel

main :: IO ()
main = do
  [n, m] <- getInts
  pairs <- replicateM m $ do
    [a, b] <- getInts
    return (a, b)
  print $ solve n m pairs
