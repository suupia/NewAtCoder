{-# LANGUAGE CPP #-}
import Control.Monad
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
  [n, m] <- getInts
  pairs <- replicateM m $ do
    [a, b] <- getInts
    return (a, b)
  let candidates = [i | i <- [1..n], i `notElem` [b | (_, b) <- pairs]]
  print $ if length candidates == 1
    then head candidates
    else -1

