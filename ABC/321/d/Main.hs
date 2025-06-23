{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 二分探索: P - Ai より小さい B_j の個数を返す
binarySearch :: Int -> [Int] -> Int
binarySearch x bs = go 0 (length bs)
  where
    go l r
      | l >= r = l
      | bs !! mid < x = go (mid + 1) r
      | otherwise = go l mid
      where mid = (l + r) `div` 2

main :: IO ()
main = do
  [n, m, p] <- getInts
  a <- getInts
  b <- getInts
  let bSorted = sort b
      bSum = scanl' (\acc x -> acc + fromIntegral x) 0 bSorted  -- 長さ m + 1
      ans = sum [ calc ai | ai <- a ]
          where
            calc ai =
              let k = binarySearch (p - ai) bSorted
                  ai' = fromIntegral ai
                  k' = fromIntegral k
                  m' = fromIntegral m
                  p' = fromIntegral p
              in ai' * k' + bSum !! k + p' * (m' - k')
  print ans
