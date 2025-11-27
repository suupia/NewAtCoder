{-# LANGUAGE CPP #-}

import           Control.Monad
import           Control.Monad.ST
import           Control.Monad.State
import qualified Data.Array.IArray            (IArray)
import qualified Data.Array.IArray            as A
import           Data.Array.Unboxed           (UArray)
import           Data.Bool
import qualified Data.ByteString.Builder      as BSB
import qualified Data.ByteString.Char8        as BS
import qualified Data.ByteString.Lazy.Char8   as BSL
import           Data.Char
import           Data.Foldable
import           Data.HashMap.Strict          (HashMap)
import qualified Data.HashMap.Strict          as HashMap
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.List.Extra
import           Data.Map.Strict              (Map)
import qualified Data.Map.Strict              as Map
import           Data.Maybe
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Generic          as VG
import qualified Data.Vector.Unboxed          as VU
import           Data.Word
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

-- {{{ IO Array

getArrLn :: (A.IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArrLn reader = do
  bs <- BS.getLine
  let parsed = L.unfoldr reader bs
  let n = length parsed
  return $ A.listArray (0, n - 1) parsed

getIntArrLn :: (A.IArray a Int) => IO (a Int Int)
getIntArrLn = getArrLn (BS.readInt . BS.dropWhile isSpace)

getIntegerArrLn :: (A.IArray a Integer) => IO (a Int Integer)
getIntegerArrLn = getArrLn (BS.readInteger . BS.dropWhile isSpace)

-- | Array要素を改行区切りで出力
printArrInLines :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInLines = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty . A.elems

-- | Array要素を空白区切りで出力
printArrInSpc :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInSpc = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty . A.elems

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) (BS.filter (/= ' ') <$> BS.getLine)
  return (A.listArray @UArray b $ BS.unpack $ BS.concat xs)

printIntGrid :: (Show e, A.IArray a e, Ix v) => a (v, Int) e -> IO ()
printIntGrid grid = traverse_ (putStrLn . unwords . map show) $ chunksOf w (A.elems grid)
  where
    ((_, w1), (_, w2)) = A.bounds grid
    w = w2 + 1 - w1

printCharGrid :: (A.IArray a Char, Ix v) => a (v, Int) Char -> IO ()
printCharGrid grid = traverse_ putStrLn $ chunksOf w (A.elems grid)
  where
    ((_, w1), (_, w2)) = A.bounds grid
    w = w2 + 1 - w1

-- }}}

--- {{{ IO Vector

getVecULn :: Int -> IO (VU.Vector Int)
getVecULn n = do VU.unfoldrN n (BS.readInt . BS.dropWhile (<= ' ')) <$> BS.getLine

-- | Vector要素を改行区切りで出力
printVecInLines :: VU.Vector Int -> IO ()
printVecInLines = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty

-- | Vector要素を空白区切りで出力
printVecInSpc :: VU.Vector Int -> IO ()
printVecInSpc = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty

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
  [h, w] <- getInts
  g <- getCharGrid ((1, 1), (h, w))
  let n = min h w
  let cs =
        [ (i, j) | i <- [2 .. h - 1], j <- [2 .. w - 1],
                   g A.! (i, j) == '#',
                   let diags = [(i - 1, j - 1), (i - 1, j + 1), (i + 1, j - 1), (i + 1, j + 1)], all (\p -> g A.! p == '#') diags,
                   let cards = [(i - 1, j), (i + 1, j), (i, j - 1), (i, j + 1)], all (\p -> g A.! p == '.') cards
        ]
  let !_ = dbg ("cs", cs)
  let f grid (i, j) = length $ takeWhile (== '#') [grid A.! (i + k, j + k) | k <- [1 .. n], i + k <= h, j + k <= w]
  let xs = map (f g) cs
  let !_ = dbg ("xs", xs)
  let ys = A.accumArray (+) 0 (1, n) (map (,1) xs) :: UArray Int Int
  printArrInSpc ys
