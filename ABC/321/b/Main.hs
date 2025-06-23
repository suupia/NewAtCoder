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

score :: [Int] -> Int
score = sum . init . tail . sort

safeMinimum :: [Int] -> Int
safeMinimum [] = -1 
safeMinimum xs = minimum xs


main :: IO ()
main = do
  [n, x] <- getInts
  as <- getInts
  let ans = safeMinimum $ [i | i <- [0..100], let xs = i : as, score xs >= x]
  print ans 
