{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.Array.IArray            as IA
import           Data.Array.Unboxed           (UArray)
import qualified Data.ByteString.Char8        as BS
import           Data.Char
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.Maybe
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Unboxed          as VU
import           Debug.Trace                  (traceShow)
import qualified Data.Map.Strict as M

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
  [q] <- getInts
  qs <- replicateM q getInts
  foldM_
    ( \mp query ->
        case query of
          [1, x] -> do
            let !_ = dbg ("1:keys", M.keys mp, ", elems", M.elems mp)
            return $ M.insertWith (+) x 1 mp
          [2, x] -> do
            let !_ = dbg ("2:keys", M.keys mp, ", elems", M.elems mp)
            let temp = M.insertWith (flip (-)) x 1 mp
            let v = M.findWithDefault 0 x temp
            let next = if v == 0 then M.delete x mp else temp
            return next 
          [3] -> do
            let !_ = dbg ("3:keys", M.keys mp, ", elems", M.elems mp)
            let res = length . filter (/= 0) . M.elems $ mp
            let res = M.size mp
            print res
            return mp
          _ -> error "invalid"
    )
    M.empty
    qs
