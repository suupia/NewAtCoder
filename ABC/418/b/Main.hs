{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array
import Data.List.Extra

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

safeMaximum [] = 0
safeMaximum xs = maximum xs

main :: IO ()
main = do
  s <- getLine
  let n = length s
  let arr = listArray (0, n-1) (map (\c -> if c == 't' then (1 :: Int) else 0) s)
  let s' = zip s [0..]
  let calcRate :: Int -> Int -> Double
      calcRate l r
       | arr ! l /= 1 || arr ! r /= 1 = 0
       | otherwise =
           let tCount = sum . drop l . dropEnd (n - r - 1) $ elems arr
               total = r - l + 1
               !_ = dbg ("tCount", tCount, "total", total)
           in fromIntegral (tCount - 2) / fromIntegral (total - 2)
  let ans = safeMaximum [calcRate l r | (c, l) <- s', c == 't', r <- [l+2..n-1]]
  print ans
