{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  [n] <- getInts
  grid <- getCharGrid ((0, 0), (n - 1, n - 1))
  let cowCounts = listArray @UArray (0, n - 1) [cnt | i <- [0 .. n - 1], let cnt = length . filter (== 'o') $ [grid ! (i, j) | j <- [0 .. n - 1]]]
      rowCounts = listArray @UArray (0, n - 1) [cnt | j <- [0 .. n - 1], let cnt = length . filter (== 'o') $ [grid ! (i, j) | i <- [0 .. n - 1]]] 
      !_ = dbg (cowCounts, rowCounts)
      ans = sum [(vi - 1) * (vj - 1) | i <- [0 .. n - 1], let vi = cowCounts ! i, j <- [0 .. n - 1], let vj = rowCounts ! j, grid ! (i, j) == 'o']
  print ans
