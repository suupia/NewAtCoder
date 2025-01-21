{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Data.Array.IArray
import Data.Array.Unboxed (UArray)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray b $ concat xs)

{-- Main --}

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getGrid ((1, 1), (h, w)) 
  let rowSum = listArray @UArray (1, h) [sum [grid ! (i, j) | j <- [1..w]] | i <- [1..h]]
      colSum = listArray @UArray (1, w) [sum [grid ! (i, j) | i <- [1..h]] | j <- [1..w]]
  let ans = listArray @UArray ((1, 1), (h, w)) $ concat [[rowSum ! i + colSum ! j - grid ! (i, j) | j <- [1..w]] | i <- [1..h]]
  forM_ [1..h] $ \i -> do
    putStrLn $ unwords $ [show (ans ! (i, j)) | j <- [1 .. w]]

