{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Data.Ord
import Debug.Trace (traceShow)
import GHC.Integer (integerToInt)
import Data.List.Extra (minimumOn)

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, k'] <- getIntegers
  as <- sort <$> getIntegers
  let k = fromIntegral k' :: Int
  let bs = zipWith (-) (tail as) as
  let !_ = dbg bs
  let v0 = sum . take k $ bs
  let cs = reverse . take k $ bs
  let ds = reverse bs
  let !_ = dbg v0 
  let f [] [] cur = [cur]   
      f [] _ cur = [cur]
      f _ [] cur = [cur]
      f (c : cs) (d : ds) cur = let next = cur - c + d in next : f cs ds next
  let xs = v0 : take k (f cs ds v0)
  let !_ = dbg xs
  let ans = maximum as - minimum as - maximum xs
  print ans
