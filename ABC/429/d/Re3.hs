{-# LANGUAGE CPP #-}

import           Control.Monad
import           Control.Monad.ST
import qualified Data.Array.IArray            (IArray)
import qualified Data.Array.IArray            as A
import           Data.Array.Unboxed           (UArray)
import           Data.Bool
import qualified Data.ByteString.Char8        as BS
import           Data.Char
import           Data.HashMap.Strict          (HashMap)
import qualified Data.HashMap.Strict          as HashMap
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.Map.Strict              (Map)
import qualified Data.Map.Strict              as Map
import           Data.Maybe
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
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

-- | Generalized Array Reader using a ByteString parser
getArray :: (A.IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArray reader = do
  bs <- BS.getLine
  let parsed = L.unfoldr reader bs
  let n = length parsed
  return $ A.listArray (0, n - 1) parsed

getIntArray :: (A.IArray a Int) => IO (a Int Int)
getIntArray = getArray (BS.readInt . BS.dropWhile isSpace)

getIntegerArray :: (A.IArray a Integer) => IO (a Int Integer)
getIntegerArray = getArray (BS.readInteger . BS.dropWhile isSpace)

-- | Get a 2D integer grid as a UArray
getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (A.listArray @UArray b $ BS.unpack $ BS.concat xs)

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

printYn :: Bool -> IO ()
printYn = putStrLn . bool "No" "Yes"

-- }}}

-- {{{ List

-- | Count the number of elements satisfying a predicate
countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

-- }}}

-- {{{ Binary Search

-- 最初の True（なければ hi）
firstTrue :: (Integral a) => a -> a -> (a -> Bool) -> a
firstTrue lo hi f = go lo hi
  where
    go l r
      | l >= r = r
      | otherwise =
          let m = (l + r) `div` 2
           in if f m then go l m else go (m + 1) r

-- 最初の False（なければ hi)
firstFalse :: (Integral a) => a -> a -> (a -> Bool) -> a
firstFalse lo hi f = firstTrue lo hi (not . f)

-- 最後の True（なければ lo - 1）
lastTrue :: (Integral a) => a -> a -> (a -> Bool) -> a
lastTrue lo hi f = firstFalse lo hi f - 1

-- 最後の False（なければ lo - 1）
lastFalse :: (Integral a) => a -> a -> (a -> Bool) -> a
lastFalse lo hi f = firstTrue lo hi f - 1

-- }}}

--- {{{ DP

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( A.IArray a e,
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
  let dp = A.accumArray combine initial (l, u) v0s
   in L.foldl' transition dp xs
  where
    transition dp x =
      A.accum combine dp $
        concatMap (filter (A.inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

-- 畳み込みDP
-- 時間的遷移時に、状態空間は前の状態を引き継がず都度リセットされる (accumArray)
-- ex) accumArrayDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumArrayDP ::
  ( A.IArray a e,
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
  let dp = A.accumArray combine initial (l, u) v0s
   in L.foldl' transition dp xs
  where
    transition dp x =
      A.accumArray combine initial (l, u) $
        concatMap (filter (A.inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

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
  [n, m, c] <- getInts
  al <- getInts
  let av = VU.fromList al
  let xs = VU.modify VAIT.sort av
  let !_ = dbg ("xs", xs)
  let ys = VU.group xs 
  let !_ = dbg ("ys", ys)
  let poss = VU.fromList $ L.map VU.head ys
  let !_ = dbg ("poss", poss)
  let cnts = VU.fromList $ L.map VU.length ys
  let !_ = dbg ("cnts", cnts)
  let cnt2s = VU.concat [cnts, cnts]
  let !_ = dbg ("cnt2s", cnt2s)
  let sv = VU.scanl' (+) 0 cnt2s
  let !_ = dbg ("sv", sv)
  let hiPoss = 2 * VU.length poss - 1
  let posLen = VU.length poss 
  let indexes = VU.fromList [0 .. (posLen - 1)] 
  let ends = VU.map (\i -> firstTrue 0 hiPoss (\j -> sv VU.! (j + 1) - sv VU.! i - cnt2s VU.! i >= c) ) indexes 
  let !_ = dbg ("ends", ends)
  --let gaps = VU.zipWith (-) (VU.tail $ VU.snoc poss m) poss
  let gaps = VU.map (\i -> bool (poss VU.! (i + 1) - poss VU.! i) (poss VU.! 0 + m - poss VU.! i) (i == posLen - 1)) indexes
  let !_ = dbg ("gaps", gaps)
  let enCnts = VU.zipWith (\i j -> sv VU.! (j + 1) - sv VU.! i - cnt2s VU.! i ) indexes ends
  let !_ = dbg ("enCnts", enCnts)
  let ans = VU.sum $ VU.zipWith (*) enCnts gaps
  print ans
