{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array            (Array)
import qualified Data.Array.IArray     as IA
import           Data.Array.Unboxed    (UArray)
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.Ix               (Ix)
import qualified Data.List             as L
import qualified Data.Map              as M
import           Data.Maybe
import           Debug.Trace           (traceShow)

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
  let parsed = L.unfoldr reader bs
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
  return (IA.listArray b $ concat xs)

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
lowerBound :: (IA.IArray a e, Ord e) => a Int e -> e -> Int -> Int -> Int
lowerBound s key l r = go (l, r + 1)
  where
    go (l, r)
      | s IA.! l >= key = l
      | l + 1 == r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if s IA.! m < key
                then go (m, r)
                else go (l, m)

-- | General-purpose binary search on integer domain.
--   Finds the largest x in [l, r) such that f x == True.
binarySearch :: (Integral a) => (a -> Bool) -> a -> a -> a
binarySearch f l r = go l r
  where
    go l r
      | l + 1 == r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if f m
                then go l m
                else go m r

-- }}}

--- {{{ DP

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( IA.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumDP f combine initial (l, u) v0s xs =
  let dp = IA.accumArray combine initial (l, u) v0s
   in L.foldl' transition dp xs
  where
    transition dp x =
      IA.accum combine dp $
        concatMap (filter (IA.inRange (IA.bounds dp) . fst) . (`f` x)) (IA.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- IA.assocs dp, acc /= initial])

-- 畳み込みDP
-- 時間的遷移時に、状態空間は前の状態を引き継がず都度リセットされる (accumArray)
-- ex) accumArrayDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumArrayDP ::
  ( IA.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumArrayDP f combine initial (l, u) v0s xs =
  let dp = IA.accumArray combine initial (l, u) v0s
   in L.foldl' transition dp xs
  where
    transition dp x =
      IA.accumArray combine initial (l, u) $
        concatMap (filter (IA.inRange (IA.bounds dp) . fst) . (`f` x)) (IA.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- IA.assocs dp, acc /= initial])

-- }}}

-- {{{ Debug

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- }}}

{-- Run Length --}
rle :: (Eq a) => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . L.group

main :: IO ()
main = do
  [n', m, c'] <- getIntegers
  let n = fromIntegral n' :: Int
  let c = fromIntegral c' :: Int
  as <- L.sort <$> getIntegers
  let xs = rle as
  let !_ = dbg ("xs", xs)
  let ys = xs ++ xs
  let !_ = dbg ("ys", ys)
  let zs = scanl (+) 0 (map snd ys)
  let !_ = dbg zs
  let m = 2 * n + 1
  let ws = IA.listArray (0, m) zs :: UArray Int Int
  let cs =
        map
          ( \i ->
              binarySearch
                ( \j ->
                    let wr = ws IA.! j
                        wl = ws IA.! i
                        !_ = dbg ("i", i, "j", j, "wr", wr, "wl", wl, "wr - wl", wr - wl)
                     in wr - wl >= c
                )
                i
                m
          )
          [0 .. n - 1]
  let !_ = dbg cs

  let !_ = dbg n
  return ()
