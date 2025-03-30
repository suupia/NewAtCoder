import Control.Monad
import qualified Data.Array as A
import Data.Array.Base (unsafeThaw)
import Data.Array.ST
import Data.Array.IArray (Array, (!), listArray)
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List (unfoldr)

type Pair = (Int, Int)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [t] <- getInts
  testCases <- replicateM t $ do
    [n] <- getInts
    as <- getInts
    return (n, as)
  forM_ testCases $ \(n, as) -> print (solve n as)

-- メインの解法
solve :: Int -> [Int] -> Int
solve n as = sum $ countValidPairs as (-2) (-2) initialTable
  where
    initialTable = A.listArray (1, n) (repeat (-1, -1)) :: A.Array Int Pair

-- 条件を満たす (a,b) のペアを見つけて数える
countValidPairs :: [Int] -> Int -> Int -> A.Array Int Pair -> [Int]
countValidPairs [] _ _ _ = []
countValidPairs (x:xs) prev prev2 table
  -- スタート時 or 同値 or 前回と同じ
  | prev == -2 || x == prev || prev == prev2 = countValidPairs xs x prev table
  | otherwise =
      let (first, second) = table ! prev
          updatedTable = updateTable table prev (x, prev2)
      in
        if first == -1 then
          countValidPairs xs x prev updatedTable
        else if first == x || second == x then
          1 : countValidPairs xs x prev updatedTable
        else
          countValidPairs xs x prev updatedTable

-- 配列の特定要素を書き換えて新しい Array を返す
updateTable :: A.Array Int Pair -> Int -> Pair -> A.Array Int Pair
updateTable arr idx val = runSTArray $ do
  marr <- unsafeThaw arr
  writeArray marr idx val
  return marr
