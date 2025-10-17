{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, q] <- getInts
  xs <- getInts
  let initArr = listArray (1, q) xs :: UArray Int Int
  let !_ = dbg initArr
  let ans = foldl (\x acc -> if x == 0 then -1 else acc // [(x, x)]) initArr xs
  let !_ = dbg ans
  let !_ = dbg n
  print n
