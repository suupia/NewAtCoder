{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.Array.IArray            as IA
import           Data.Array.Unboxed           (UArray)
import           Data.Bool
import qualified Data.ByteString.Char8        as BS
import           Data.Char
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.Maybe
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Unboxed          as VU
import           Debug.Trace                  (traceShow)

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

printYn :: Bool -> IO ()
printYn = putStrLn . bool "No" "Yes"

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

-- | lowerBound lo hi f
--   Find the smallest value x ∈ [lo, hi) such that f x == True.
--   If no such x exists, returns hi.
--   ex) x x o o o
lowerBound :: (Integral a) => a -> a -> (a -> Bool) -> a
lowerBound lo hi f = go lo hi
  where
    go l r
      | l >= r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if f m
                then go l m -- shrink right if True
                else go (m + 1) r -- move right if False

-- | upperBound lo hi f
--   Find the largest value x ∈ [lo, hi) such that f x == True.
--   If all are False, returns lo - 1.
--   ex) o o o x x
upperBound :: (Integral a) => a -> a -> (a -> Bool) -> a
upperBound lo hi f = go lo hi
  where
    go l r
      | l + 1 == r = l
      | otherwise =
          let m = (l + r) `div` 2
           in if f m
                then go m r -- move right while True
                else go l m -- shrink right if False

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

main :: IO ()
main = do
  [n, a, b] <- getInts
  s <- getLine
  let s' = map (\c -> if c == 'a' then 1 else 0) s
  let t' = map (\c -> if c == 'b' then 1 else 0) s
  let sv = VU.fromList s' :: VU.Vector Int
  let as = VU.scanl' (+) 0 (VU.fromList s')
  let bs = VU.scanl' (+) 0 (VU.fromList t') :: VU.Vector Int
  let !_ = dbg as
  let !_ = dbg bs
  let xs = [
             res | i <- [0..n-1],
             let jah = lowerBound i (n - 1) (\k -> as VU.! (k + 1) - as VU.! i >= a + 1),
             let jal = lowerBound i (n - 1) (\k -> as VU.! (k + 1) - as VU.! i >= a ),
             let jb = lowerBound i (n - 1) (\k -> bs VU.! (k + 1) - bs VU.! i >= b),
             let !_ = dbg (i, jal, jah, jb),
             let res = min jah (jb - 1) - jal + 1 
            ]
  let !_ = dbg xs
  let ys = filter (>0) xs
  let ans = sum ys
  print ans
