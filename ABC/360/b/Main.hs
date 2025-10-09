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
  [s, t] <- words <$> getLine
  let sLen = length s
  let checkIndex w i = [v | k <- [0..100], let v = i + k * w, v < sLen]
  let f w i = map (s !!) (checkIndex w i)
  let ans = or [f w i == t | w <- [1..(sLen - 1)], i <- [0..(w-1)]]
  putStrLn $ if ans then "Yes" else "No"
  return ()
