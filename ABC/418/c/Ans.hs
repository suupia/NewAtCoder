{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.Array            as A
import qualified Data.Array.IArray     as IA
import qualified Data.ByteString.Char8 as BS
import           Data.List
import           Data.Maybe
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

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

-- | Given a sorted array @s@ and a value @key@, find the smallest index @i@
--   such that @s!i > key@. If no such index exists, return @hi+1@.
--   This function requires:
--   > import qualified Data.Array.IArray as IA
upperBound :: (IA.IArray a e, Ord e) => a Int e -> e -> Int
upperBound s key = go (lo, hi + 1)
  where
    (lo, hi) = IA.bounds s
    go (l, r)
      | s IA.! l > key = l
      | l + 1 == r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if s IA.! m <= key
                then go (m, r)
                else go (l, m)

main :: IO ()
main = do
  [n, q] <- getInts
  as <- getInts
  bs <- replicateM q $ do
    [b] <- getInts
    return b

  let sortedAs :: A.Array Int Int
      sortedAs = A.listArray (0, n - 1) (sort as)

  let ss = scanl (+) 0 (A.elems sortedAs)
  let sArr :: A.Array Int Int
      sArr = A.listArray (0, n) ss

  let lb = lowerBound sortedAs
  let badSum b = sArr A.! lb b -- < b の総和
  let goodCount b = n - lb b -- >= b の個数
  let solve b =
        if goodCount b == 0
          then -1
          else badSum b + (b - 1) * goodCount b + 1

  mapM_ (print . solve) bs
