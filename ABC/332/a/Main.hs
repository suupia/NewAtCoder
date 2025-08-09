{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getPairs :: IO (Int, Int)
getPairs = do
  [x, y] <- getInts
  return (x, y)

main :: IO ()
main = do
  [n, s, k] <- getInts
  pqs <- replicateM n getPairs
  let total = sum $ map (uncurry (*)) pqs
  let ans = if total >= s then total else total + k
  print ans
