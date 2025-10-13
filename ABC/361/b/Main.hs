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
  [a, b, c, d, e, f] <- getInts
  [g, h, i, j, k, l] <- getInts
  let x1l = min a d
      x1h = max a d
      y1l = min b e
      y1h = max b e
      z1l = min c f
      z1h = max c f
      x2l = min g j
      x2h = max g j
      y2l = min h k
      y2h = max h k
      z2l = min i l 
      z2h = max i l
      isX = not (x1h <= x2l || x2h <= x1l)
      isY = not (y1h <= y2l || y2h <= y1l)
      isZ = not (z1h <= z2l || z2h <= z1l)
      ans = isX && isY && isZ
  putStrLn $ if ans then "Yes" else "No"
