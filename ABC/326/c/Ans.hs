{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List
import Data.Maybe (fromJust)
import qualified Data.IntMap.Strict as IM
import Data.Array.Unboxed
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 二分探索：条件を満たす最小のインデックスを返す
binarySearch :: Int -> Int -> (Int -> Bool) -> Int
binarySearch low high p
  | low >= high = high
  | p mid       = binarySearch low mid p
  | otherwise   = binarySearch (mid + 1) high p
  where mid = (low + high) `div` 2

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts

  -- 座標ごとの出現回数を数える（ソート＆グループでも良いが IntMap の方が明確）
  let counts = IM.toAscList $ IM.fromListWith (+) [(a, 1 :: Int) | a <- as]
      len = length counts
      xsArr = listArray (0, len - 1) (map fst counts) :: UArray Int Int
      freqList = map snd counts
      prefixArr = listArray (0, len) (scanl' (+) 0 freqList) :: UArray Int Int

  let res = maximum
        [ let x = xsArr ! i
              r = binarySearch i len (\j -> j == len || xsArr ! j >= x + m)
          in prefixArr ! r - prefixArr ! i
        | i <- [0 .. len - 1]
        ]

  print res
