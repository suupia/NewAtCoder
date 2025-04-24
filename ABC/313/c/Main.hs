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

main :: IO ()
main = do
  [n] <- getIntegers
  as <- sort <$> getIntegers
  let !_ = dbg as
  let (m, r) = sum as `divMod` n
  let eqs = sort $ [m + rr | i <- [1..n], let rr = if i <= r then 1 else 0]
  let ans = sum $ zipWith (\a b -> abs (a - b)) as eqs
  print $ (ans `div` 2)
