{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Data.Set qualified as Set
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
  [n, k] <- getInts
  s <- getLine
  let subs = [take k . drop i $ s | i <- [0..n-k]]
  let !_ = dbg subs
  let countSub x = length [() | sub <- subs, x == sub]
  let cnts = [countSub x | x <- subs]
  let ans = maximum cnts 
  print $ ans
  let ys = [subs !! i | i <- [0..n-k], cnts !! i == ans]
  let zs = sort . Set.toList . Set.fromList $ ys
  putStrLn $ unwords zs 
