{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [sx, xy] <- getIntegers
  [tx, ty] <- getIntegers
  let sx' = if even sx then sx + 1 else sx
      tx' = if even tx then tx + 1 else tx
      dx = abs (tx' - sx') 
      dy = abs (ty - xy)
      ans = minimum [dx, dy, (dx + dy) `div` 2 + (dx + dy) `mod` 2]
  print ans

