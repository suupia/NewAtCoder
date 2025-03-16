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

solve :: Int -> [Int] -> [Int] -> Int -> Int
solve _ [] _ cur = cur
solve _ _ [] cur = cur
solve d (a:as) (b:bs) cur
  | abs (a - b) <= d && a - b >= 0 = solve d (a:as) bs (max cur (a + b))
  | abs (a - b) <= d && a - b < 0 = solve d as (b:bs) (max cur (a + b)) 
  | abs (a - b) > d && a - b >= 0 = solve d as (b:bs) cur
  | abs (a - b) > d && a - b < 0 = solve d (a:as) bs cur 
  | otherwise = solve d as bs cur

main :: IO ()
main = do
  [n, m, d] <- getInts
  as <- sortBy (comparing Down) <$> getInts
  bs <- sortBy (comparing Down) <$> getInts
  let !_ = dbg as
  let !_ = dbg bs
  print $ solve d as bs (-1) 
