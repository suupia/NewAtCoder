{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IO
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  let before = listArray (1, n) (repeat '-') :: UArray Int Char
  let ans = if even n then before // [(n `div` 2, '='), (n `div` 2 + 1, '=')] else before // [(n `div` 2 + 1, '=')]
  putStrLn $ elems ans
