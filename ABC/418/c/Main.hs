{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Debug.Trace (traceShow)
import Data.Array

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

boundLT :: Int -> Array Int Int -> Int
boundLT m s = binarySearch (fst . bounds $ s, (snd . bounds $ s) + 1)
  where
    binarySearch (l, r)
      | s!l >= m = l
      | l + 1 == r = r
      | otherwise =
          let mid = (l + r) `div` 2
          in if s!mid < m
             then binarySearch (mid, r)
             else binarySearch (l, mid)

main :: IO ()
main = do
  [n, q] <- getInts
  as <- getInts
  bs <- replicateM q $ do
      [b] <- getInts
      return b
  let sortedAs = listArray (0, n-1) $ sort as
  let ss = scanl (+) 0 (elems sortedAs)
  let sArr = listArray (0, n) ss
  let badSum b = sArr ! boundLT b sortedAs 
  let goodCount b = n - boundLT b sortedAs
  let solve b = if goodCount b == 0 then -1 else badSum b + (b - 1) * goodCount b + 1
  let ans = map solve bs
  mapM_ print ans
