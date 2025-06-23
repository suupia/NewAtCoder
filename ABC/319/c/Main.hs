{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed (UArray, listArray)
import Data.Array.IArray
import Data.Maybe

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray b $ concat xs)

gakkari :: [Int] -> Bool
gakkari [] = False
gakkari (x:y:[]) = False
gakkari (x:y:z:xs) = if x == y && x /= z then True else gakkari (y:z:xs)

main :: IO ()
main = do
  let m = 3 
  grid <- getIntGrid ((0, 0), (m - 1, m - 1)) 
  let gridList = [grid ! (i, j) | i <- [0..m-1], j <- [0..m-1]]
  -- let !_ = dbg gridList
  -- let gakkari = length [() | i <- [0..8], j <- [0..8], k <- [0..8], gridList !! i == gridList !! j, gridList !! i /= gridList !! k, i /= j, j /= k, i /= k]
  -- let !_ = dbg gakkari
  -- let all = 9 * 8 * 7
  -- let !_ = dbg all
  -- let ans = fromIntegral gakkari / fromIntegral all :: Double
  let pss = permutations gridList 
  let gCount = length[() | ps <- pss, gakkari ps]
  let !_ = dbg gCount
  let all = length pss
  let !_ = dbg all
  let ans = fromIntegral gCount / fromIntegral all :: Double
  print ans 
