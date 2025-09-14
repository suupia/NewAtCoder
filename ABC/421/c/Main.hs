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
  [n] <- getInts
  s <- getLine
  let xs = map fst $ filter (\(i, c) -> c == 'A') $ zip [0..] s
  let ys = map fst $ filter (\(i, c) -> even i) $ zip [0..] s
  let zs = map fst $ filter (\(i, c) -> odd i) $ zip [0..] s
  let !_ = dbg ("xs", xs, "ys", ys)
  let ans = min xyRes xzRes
       where xyRes = sum $ zipWith (\x  y -> abs (x - y)) xs ys 
             xzRes = sum $ zipWith (\x  z -> abs (x - z)) xs zs
  print ans
