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
  [n] <- getInts
  as <- getInts
  ws <- getInts
  let xs = sort $ zip as ws
  let ys = groupBy (\a b -> fst a == fst b) xs
  let zs = map (map snd) ys
  let ds = map (sortOn Down) zs
  let es = map (\w -> if length w == 1 then 0 else sum . tail $ w) ds
  let ans = sum es
  print ans 
