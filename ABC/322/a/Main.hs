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

safeHead [] = -1
safeHead (x:_) = x

main :: IO ()
main = do
  [n] <- getInts
  s <- getLine
  let ans = safeHead $ sort [i + 1 | i <- [0..n-1-2], s !! i == 'A', s !! (i+1) == 'B', s !! (i+2) == 'C']
  print ans 
