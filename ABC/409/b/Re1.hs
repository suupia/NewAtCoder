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

f as x = len >= x 
    where 
      len = length $ filter (>= x) as

main :: IO ()
main = do
  [n] <- getInts
  as <- sort <$> getInts
  let ans = maximum [i | i <- [0..n], f as i]
  print ans 
