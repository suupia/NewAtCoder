{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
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

{-- Main --}

main :: IO ()
main = do
  s <- getLine
  let s' = listArray (0, length s - 1) s :: UArray Int Char
  let n = length s
  let ans = length [(i, j, k) | i <- [0..n-1], j <- [i+1..n-1], k <- [j+1..n-1], s' ! i == 'A' && s' ! j == 'B' && s' ! k == 'C', j - i == k - j]
  print ans 
