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

divCeil :: Integer -> Integer -> Integer
divCeil x y = (x + y - 1) `div` y

main :: IO ()
main = do
  [a, m, l, r] <- getIntegers
  let kl = (l - a) `divCeil` m
      kr = (r - a) `div` m
      ans = kr - kl + 1
  print ans
