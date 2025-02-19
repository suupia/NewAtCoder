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
  n <- getInt
  s <- getLine
  let s' = zip [0..] s
  let as = map fst $ filter (\(i, c) -> c == '1') s'
  let as' = listArray (0, length as - 1) as :: UArray Int Int
  let m = length as
  let middle = m `div` 2 
  let middleValue = as' ! middle
  let startI = middleValue - middle
  let ans = sum [abs (as' ! i - (startI + i)) | i <- [0..m-1]]

  print ans 
