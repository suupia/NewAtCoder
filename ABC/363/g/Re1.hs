{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Debug.Trace (traceShow)
import qualified Data.Array.IArray as IA
import Data.Array.Unboxed (UArray, listArray)
import Control.Monad (replicateM)
import Data.Char (isSpace)
import Data.List (unfoldr)

-- {{{ IO

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

-- }}}

-- {{{ Array

-- | Generalized Array Reader using a ByteString parser
getArray :: (IA.IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArray reader = do
  bs <- BS.getLine
  let parsed = unfoldr reader bs
  let n = length parsed
  return $ IA.listArray (0, n - 1) parsed

getIntArray :: (IA.IArray a Int) => IO (a Int Int)
getIntArray = getArray (BS.readInt . BS.dropWhile isSpace)

getIntegerArray :: (IA.IArray a Integer) => IO (a Int Integer)
getIntegerArray = getArray (BS.readInteger . BS.dropWhile isSpace)

-- | Get a 2D integer grid as a UArray
getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray b $ concat xs)

-- }}}

-- {{{ Util

-- | Count the number of elements satisfying a predicate
countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

-- }}}

-- {{{ Bound Search

-- | Given a sorted array @s@ and a value @key@, find the smallest index @i@
--   such that @s!i > key@. If no such index exists, return @hi+1@.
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

-- }}}

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

binarySearch :: (Integral a) => (a -> Bool) -> a -> a
binarySearch f n = go 0 n
  where
    go l r
      | l == r = l
      | otherwise =
        let m = (l + r) `div` 2
         in if f m then go l m else go (m + 1) r

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let total = sum as
  let isInfinite = total <= m
  let ans = binarySearch (\a -> a*n <= m) (maximum as)
  putStrLn $ if isInfinite then "infinite" else show ans

