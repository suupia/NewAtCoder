{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Ord

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, d, p] <- getInts
  fs <- sortOn Down <$> getInts
  let !_ = dbg fs
  let 
     solve [] = 0
     solve plans = cost + solve remain
        where
          next = take d plans
          cost = min (sum next) p
          remain = drop d plans
  let ans = solve fs
  print ans 
