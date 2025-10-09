{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Data.Ord
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m] <- getInts
  xs <- sort <$> getInts
  let ys = zipWith (-) (tail xs) xs
  let zs = drop (n - 1) . sortOn Down $ ys 
  let ans = sum zs
  print ans
