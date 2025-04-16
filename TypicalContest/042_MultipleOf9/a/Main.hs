{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

comb n k = fact n `div` (fact k * fact (n - k))
  where
    fact x = product [1..x]

main :: IO ()
main = do
  [k] <- getIntegers
  let n = k `div` 9
      m = 1000000007
      e = sum[comb 8 (i-1) | i <- [1..9]]
      ans = ((e `mod` m) ^ (n `mod` m)) `mod` m
  let !_ = dbg ans
  let !_ = dbg ( (e `mod` m) ^ (n `mod` m))
  print $ if k `mod` 9 == 0
           then ans
           else 0

-- x + y + x = k (x, y, z >= 1)を考えたが、これだと、x, y, z <= 9の条件が抜けている
