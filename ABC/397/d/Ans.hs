{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Maybe (fromJust)
import Debug.Trace (traceShow)

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 整数の立方根（m以下となる最大の整数rを求める）
cubeRoot :: Integer -> Integer
cubeRoot m = bs 0 (m+1)
  where
    bs lo hi
      | lo+1 == hi = lo
      | mid^3 <= m = bs mid hi
      | otherwise  = bs lo mid
      where mid = (lo+hi) `div` 2

-- yが固定のとき、[lo,hi]区間で x^3 - y^3 = target となるxを二分探索する
binarySearch :: Integer -> Integer -> Integer -> Integer -> Maybe Integer
binarySearch y lo hi target
  | lo > hi   = Nothing
  | otherwise =
      let mid = (lo + hi) `div` 2
          diff = mid^3 - y^3
      in if diff == target
           then Just mid
           else if diff < target
                  then binarySearch y (mid+1) hi target
                  else binarySearch y lo (mid-1) target

main :: IO ()
main = do
  n <- getInteger
  -- 最小の差 (x-y=1) であれば、 x^3 - y^3 = 3y^2 + 3y + 1 となるので、
  -- y > sqrt(n/3) では成立し得ない。よって y の探索範囲はこれで十分。
  let maxY = floor (sqrt (fromIntegral n / 3)) + 1
  let ans = [ (x,y) 
            | y <- [1..maxY]
            , let xLo = y + 1
                  xHi = cubeRoot (n + y^3) + 1
            , Just x <- [binarySearch y xLo xHi n]
            ]
  if null ans 
    then print (-1)
    else let (x,y) = head ans
         in putStrLn $ unwords $ map show [x, y]
