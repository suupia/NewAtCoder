{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Debug.Trace (traceShow)
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Algorithms.Intro qualified as VAI

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do 
  [n, k] <- getInts
  as <- sort <$> getInts
  let a = VU.fromList as :: VU.Vector Int
      b = VU.generate (k + 1) (\i -> a VU.! (i + (n - k - 1)) - a VU.! i)
      ans = VU.minimum b 
  print ans
