{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray qualified as IA
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- | Given a sorted array @s@ and a value @key@, find the smallest index @i@
--   such that @s!i >= key@. If no such index exists, return @hi+1@.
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
  [n, q] <- getInts
  as <- sort <$> getInts
  bs <- replicateM q $ do
      [b] <- getInts
      return b
  let ss = scanl (+) 0 as
      sArr = listArray (0, n+1) ss :: UArray Int Int
      aArr = listArray (0, n) as :: UArray Int Int
      ans = [res | b <- bs, let k = lowerBound aArr b, let res = if k == n + 1 then -1 else sArr ! k + (n - k) * (b - 1) + 1]
      !_ = dbg ("ans", ans)
  mapM_ print ans
