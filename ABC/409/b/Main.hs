{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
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
  [n] <- getInts
  as <- getInts
  let as' = sort as
  let xs = zip as' [0..]
  let ys = map (\(x, i) -> (x, n - i)) xs
  let ans = fst $ last $ takeWhile (\(x, y) -> x <= y) ys
  let !_ = dbg n
  print ans 
