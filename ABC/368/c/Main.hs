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

-- 最初の True（なければ hi）
firstTrue :: (Integral a) => a -> a -> (a -> Bool) -> a
firstTrue lo hi f = go lo hi
  where
    go l r
      | l >= r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if f m then go l m else go (m + 1) r

-- 最初の False（なければ hi）: C++の upper_bound に相当
firstFalse :: (Integral a) => a -> a -> (a -> Bool) -> a
firstFalse lo hi f = firstTrue lo hi (not . f)

-- 最後の True（なければ lo-1）
lastTrue :: (Integral a) => a -> a -> (a -> Bool) -> a
lastTrue lo hi f = firstFalse lo hi f - 1

-- 最後の False（存在しなければ lo - 1）
lastFalse :: (Integral a) => a -> a -> (a -> Bool) -> a
lastFalse lo hi f = firstTrue lo hi f - 1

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

f h = if h <= 0 then 0 else addT
  where 
    q = h `div` 5
    h' = h - 5 * q
    add = if h' <= 2 then h' else 3
    addT = 3 * q + add

main :: IO ()
main = do
  [n] <- getInts
  hs <- getInts
  let ans =
        L.foldl'
          ( \t h ->
              let mt = t `mod` 3
                  nt = case mt of
                    0 -> t + f h
                    1 -> case () of
                         _ | h <= 1 -> t + 1
                           | h <= 4 -> t + 2
                           | otherwise -> (t + 2) + f (h - 4)
                    2 -> case () of
                         _ | h <= 3 -> t + 1
                           | otherwise -> (t + 1) + f (h - 3)
                    _ -> error "invalid"
                  !_ = dbg ("t", t, "mt", mt, "nt", nt)
              in nt
          )
          0 
          hs
  print ans
