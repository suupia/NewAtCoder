{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed (UArray, listArray)
import Control.Monad (replicateM)
import Data.Array.IArray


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

n = 9

justAll xs = sort xs == [1..n]

main :: IO ()
main = do
  let h = n
  let w = n
  grid <- getIntGrid ((1, 1), (h, w))
  
  let rowCondition = and [ justAll [grid ! (i, j) | j <- [1..w]] | i <- [1..h] ]
  let colCondition = and [ justAll [grid ! (i, j) | i <- [1..h]] | j <- [1..w] ]
  let boxCondition = and [ justAll [grid ! (i + a, j + b) | a <- [0..2], b <- [0..2]] | i <- [1, 4, 7], j <- [1, 4, 7] ]
  let ans = rowCondition && colCondition && boxCondition
  putStrLn $ if ans then "Yes" else "No"

