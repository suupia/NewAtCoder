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

isKaibun s = s == reverse s 

twoDiv x cur = 
    let res = x `div` 2
    in if res < 2 then cur else twoDiv res (cur + 1)

-- | Given a sorted array @s@ and a value @key@, find the smallest index @i@
--   such that @s!i >= key@. If no such index exists, return @hi+1@.
-- === Required Imports:
-- > import qualified Data.Array.IArray as IA
lowerBound :: (IA.IArray a e, Ord e) => a Int e -> e -> Int
lowerBound s key = go (lo, hi + 1)
  where
    (lo, hi) = IA.bounds s
    go (l, r)
      | s IA.! l >= key = l
      | l + 1 == r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if s IA.! m < key
                then go (m, r)
                else go (l, m)

main :: IO ()
main = do
  [n] <- getInts
  let temp = [s | i <- [0..10000], let s = show i, isKaibun s]
  let !_ = dbg temp
  let xs = [9 * 10 ^ j | i <- [0..35], let j = twoDiv i 0]
  let !_ = dbg xs
  let !_ = dbg (twoDiv 3 0)
  return () 
