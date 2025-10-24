{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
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
  [s, a, b, x] <- getInts
  let cnt = x `div` (a + b)
      remain = min a (x `mod` (a + b))
      ans = s * (a * cnt + remain)
  print ans
