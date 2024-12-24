{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Data.Array.Unboxed
import Data.Array.IArray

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

-- boundLT: 与えられた累積和配列 s に対し、s!i <= m を満たす最大の i を求める。
boundLT :: Int -> UArray Int Int -> Int
boundLT m s = binarySearch (bounds s)
  where
    binarySearch (l, r)
      | l + 1 == r = if s!r <= m then r else l
      | otherwise =
          let mid = (l + r) `div` 2
          in if s!mid <= m
             then binarySearch (mid, r)
             else binarySearch (l, mid)

main :: IO ()
main = do
  [n, t] <- getInts
  as <- getInts

  let t' = sum as
      s = listArray @UArray (1, n + 1) $ scanl' (+) 0 as
      m = t `mod` t'
      i = boundLT m s

  putStrLn . unwords . map show $ [i, m - s ! i]