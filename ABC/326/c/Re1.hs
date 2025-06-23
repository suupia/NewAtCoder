{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List
import Data.Array.Unboxed
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let sortedList = sort as
      sortedArray = listArray (0, n) (sortedList ++ [maxBound :: Int]) :: UArray Int Int
      go l r best
        | l >= n = best
        | sortedArray ! r < sortedArray ! l + m = go l (r + 1) best
        | otherwise = go (l + 1) r (max best (r - l))
  print $ go 0 0 0
