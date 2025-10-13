{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe (fromJust)
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Algorithms.Intro qualified as VAI
import Control.Monad.ST (runST)

#ifndef ATCODER
import Debug.Trace (traceShow)
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

main :: IO ()
main = do
  [n, k] <- getInts
  asList <- getInts

  -- ソート済みVectorを生成
  let asSorted = runST $ do
        v <- VU.thaw (VU.fromList asList)
        VAI.sort v
        VU.freeze v

  let len = n - k
  let diff i = (asSorted VU.! (i + len - 1)) - (asSorted VU.! i)
  let ans = VU.minimum (VU.generate (k + 1) diff)

  print ans
