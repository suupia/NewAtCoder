-- {{{ Imports and Language Extensions
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# HLINT ignore "Unused LANGUAGE pragma" #-}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-top-binds -Wno-dodgy-imports -Wno-orphans -Wno-unrecognised-pragmas #-}

import Control.Applicative
import Control.Exception
import Control.Monad
import Control.Monad.Primitive (PrimMonad, PrimState)
import Control.Monad.ST
import Control.Monad.State
import Data.Array.Base (IArray (numElements))
import Data.Array.IArray
import Data.Array.IO
import Data.Array.MArray
import Data.Array.ST
import Data.Array.Unboxed (UArray)
import Data.Bifunctor
import Data.Bits
import Data.Bool
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.Char
import Data.Coerce (coerce)
import Data.Foldable
import Data.Function
import Data.HashMap.Strict qualified as HM
import Data.HashPSQ qualified as HashPSQ
import Data.HashSet qualified as HS
import Data.Hashable qualified as Hashable
import Data.Heap qualified as Heap
import Data.IORef
import Data.IntMap.Strict qualified as IM
import Data.IntPSQ qualified as IntPSQ
import Data.IntSet qualified as IS
import Data.List
import Data.List.Extra hiding ((!?))
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Ord hiding (clamp)
import Data.STRef
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import Data.Traversable
import Data.Tuple
import Data.Tuple.Extra (first3, fst3, second3, snd3, thd3, third3)
import Data.Vector qualified as V
import Data.Vector.Algorithms.Intro qualified as VAI
import Data.Vector.Generic qualified as VG
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Debug.Trace (traceShow)
import GHC.IO (unsafePerformIO)
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import System.IO (hFlush, stdout)
-- }}}

getIntGrid' :: ((Int, Int, Int), (Int, Int, Int)) -> IO (UArray (Int, Int, Int) Int)
getIntGrid' b@((xi, yi, zi), (xj, yj, zj)) = do
  let _ = xj - xi + 1
      ySize = yj - yi + 1
      zSize = zj - zi + 1
  xs <- replicateM (zSize * ySize) getInts  -- zSize * ySize の行を取得
  let flattened = concat xs  -- 2次元リストを1次元に変換
  return (listArray @UArray b flattened)

-- -- 累積和を計算する関数
-- calculateAccumulatedGrid :: UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
-- calculateAccumulatedGrid grid = accumArray (+) 0 ((0, 0, 0), (n, n, n)) updates
--   where
--     ((xi, yi, zi), (xj, yj, zj)) = bounds grid
--     n = xj - xi + 1
--     accGrid :: UArray (Int, Int, Int) Int
--     accGrid = accumArray (+) 0 ((0, 0, 0), (n, n, n)) []
--     updates = do
--       x <- [1..n]
--       y <- [1..n]
--       z <- [1..n]
--       let value = grid ! (x-1, y-1, z-1)
--           accValue = value
--                     + accGrid ! (x-1, y, z)
--                     + accGrid ! (x, y-1, z)
--                     + accGrid ! (x, y, z-1)
--                     - accGrid ! (x-1, y-1, z)
--                     - accGrid ! (x-1, y, z-1)
--                     - accGrid ! (x, y-1, z-1)
--                     + accGrid ! (x-1, y-1, z-1)
--       return ((x, y, z), accValue)

-- x方向のみで累積和を計算する関数
calculateAccumulatedGridX :: UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
calculateAccumulatedGridX grid = grid // updates
  where
    ((xi, yi, zi), (xj, yj, zj)) = bounds grid
    updates = [((x, y, z), grid ! (x, y, z) + grid ! (x-1, y, z)) 
              | x <- [xi+1 .. xj], y <- [yi .. yj], z <- [zi .. zj]]

-- y方向のみで累積和を計算する関数
calculateAccumulatedGridY :: UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
calculateAccumulatedGridY grid = grid // updates
  where
    ((xi, yi, zi), (xj, yj, zj)) = bounds grid
    updates = [((x, y, z), grid ! (x, y, z) + grid ! (x, y-1, z)) 
              | x <- [xi .. xj], y <- [yi+1 .. yj], z <- [zi .. zj]]

-- z方向のみで累積和を計算する関数
calculateAccumulatedGridZ :: UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
calculateAccumulatedGridZ grid = grid // updates
  where
    ((xi, yi, zi), (xj, yj, zj)) = bounds grid
    updates = [((x, y, z), grid ! (x, y, z) + grid ! (x, y, z-1)) 
              | x <- [xi .. xj], y <- [yi .. yj], z <- [zi+1 .. zj]]

-- calculateAccumulatedGrid :: Int -> UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
-- calculateAccumulatedGrid n grid = array bounds' 
--     [((i, j, k), grid!(i, j, k) 
--                      + s!(i, j, k-1) 
--                      + s!(i, j-1, k) 
--                      + s!(i-1, j, k) 
--                      - s!(i, j-1, k-1) 
--                      - s!(i-1, j, k-1) 
--                      - s!(i-1, j-1, k) 
--                      + s!(i-1, j-1, k-1))
--     | i <- [1..n], j <- [1..n], k <- [1..n]]
--   where
--     bounds'@((0, 0, 0), (m1, m2, m3)) = bounds grid
--     s = array bounds' $ [((0, j, k), 0) | j <- [0..n], k <- [0..n]] 
--                       ++ [((i, 0, k), 0) | i <- [0..n], k <- [0..n]] 
--                       ++ [((i, j, 0), 0) | i <- [0..n], j <- [0..n]] 
--                       ++ assocs (calculateAccumulatedGrid n grid)

-- 追加要素を含めた累積和のグリッドを作成する関数
extendGridWithZeros :: Int -> UArray (Int, Int, Int) Int -> UArray (Int, Int, Int) Int
extendGridWithZeros n grid = array ((0, 0, 0), (n, n, n)) 
    [((i, j, k), if i == 0 || j == 0 || k == 0 then 0 else grid ! (i-1, j-1, k-1)) 
    | i <- [0..n], j <- [0..n], k <- [0..n]]


-- クエリに基づいて累積和を取得する関数
queryAccumulateGrid :: UArray (Int, Int, Int) Int -> [Int] -> Int
queryAccumulateGrid accGrid [lx, rx, ly, ry, lz, rz] = 
    accGrid ! (rx, ry, rz)
  - accGrid ! (rx, ry, lz-1)
  - accGrid ! (rx, ly-1, rz)
  - accGrid ! (lx-1, ry, rz)
  + accGrid ! (rx, ly-1, lz-1)
  + accGrid ! (lx-1, ry, lz-1)
  + accGrid ! (lx-1, ly-1, rz)
  - accGrid ! (lx-1, ly-1, lz-1)

main :: IO ()
main = do
  n <- getInt
  grid <- getIntGrid' ((0, 0, 0), (n-1, n-1, n-1))
  q <- getInt
  qs <- replicateM q getInts  -- q 回 getInts を呼び出して、リストに格納

  let !accmx = calculateAccumulatedGridX grid
  -- print "accmx"
  -- print accmx
  let !accmxy = calculateAccumulatedGridY accmx
  -- print "accmxy"
  -- print accmxy
  let !accumulatedGrid = calculateAccumulatedGridZ accmxy
  -- print "accumulatedGrid"
  -- print accumulatedGrid
  let !accumulatedGrid' = extendGridWithZeros n accumulatedGrid
  -- print "accumulatedGrid'"
  -- print accumulatedGrid'

  let ans = map (queryAccumulateGrid accumulatedGrid') qs
  -- print "ans"
  -- print ans

  mapM_ print ans


-- 2次元のとき
-- main :: IO ()
-- main = do
--   n <- getInt
--   grid <- getDigitGrid ((0, 0), (n-1, n-1))
  

{-- IO --}

yn :: Bool -> String
yn = bool "No" "Yes"

printYn :: Bool -> IO ()
printYn = putStrLn . yn

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printFlush :: (Show a) => a -> IO ()
printFlush x = print x >> hFlush stdout

printListFlush :: (Show a) => [a] -> IO ()
printListFlush xs = printList xs >> hFlush stdout

putStrLnFlush :: String -> IO ()
putStrLnFlush s = putStrLn s >> hFlush stdout

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = auto

getTuple3 :: IO (Int, Int, Int)
getTuple3 = auto

getWeightedEdge :: IO ((Int, Int), Int)
getWeightedEdge = do
  [u, v, w] <- getInts
  return ((u, v), w)

getIntArray :: (Int, Int) -> IO (UArray Int Int)
getIntArray b = listArray @UArray b <$> getInts

getCharArray :: (Int, Int) -> IO (UArray Int Char)
getCharArray b = listArray @UArray b <$> getLine

getStringArray :: IO (UArray Int Char)
getStringArray = do
  s <- BS.getLine
  return $ listArray @UArray (1, BS.length s) (BS.unpack s)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray @UArray b $ concat xs)

printCharGrid :: (IArray a Char, Ix v) => a (v, Int) Char -> IO ()
printCharGrid grid = traverse_ putStrLn $ chunksOf w (elems grid)
  where
    ((_, w1), (_, w2)) = bounds grid
    w = w2 + 1 - w1

printIntGrid :: (Show e, IArray a e, Ix v) => a (v, Int) e -> IO ()
printIntGrid grid = traverse_ (putStrLn . unwords . map show) $ chunksOf w (elems grid)
  where
    ((_, w1), (_, w2)) = bounds grid
    w = w2 + 1 - w1

{-- auto --}
-- | Read from a space-delimited `ByteString`.
class ReadBS a where
  {-# INLINE convertBS #-}
  convertBS :: BS.ByteString -> a
  default convertBS :: (Read a) => BS.ByteString -> a
  convertBS = read . BS.unpack

  -- | For use with `U.unfoldrExactN`.
  {-# INLINE readBS #-}
  readBS :: BS.ByteString -> (a, BS.ByteString)
  readBS !bs =
    let (!bs1, !bs2) = BS.break isSpace bs
     in (convertBS bs1, bs2)

  -- | For use with `U.unfoldr`.
  {-# INLINE readMayBS #-}
  readMayBS :: BS.ByteString -> Maybe (a, BS.ByteString)
  readMayBS !bs
    | BS.null bs = Nothing
    | otherwise =
        let (!bs1, !bs2) = BS.break isSpace bs
         in Just (convertBS bs1, bs2)

instance ReadBS Int where
  {-# INLINE convertBS #-}
  convertBS = fst . readBS
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS = BS.readInt

instance ReadBS Integer where
  {-# INLINE convertBS #-}
  convertBS = fst . readBS
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS = BS.readInteger

instance ReadBS Float

instance ReadBS Double

instance ReadBS Char where
  {-# INLINE convertBS #-}
  convertBS = BS.head

instance ReadBS String where
  {-# INLINE convertBS #-}
  convertBS = BS.unpack

instance ReadBS BS.ByteString where
  {-# INLINE convertBS #-}
  convertBS = id

instance (ReadBS a1, ReadBS a2) => ReadBS (a1, a2) where
  {-# INLINE convertBS #-}
  convertBS !bs0 =
    let (!a1, !bs1) = readBS (BS.dropWhile isSpace bs0)
        !a2 = convertBS (BS.dropWhile isSpace bs1)
     in (a1, a2)
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS !bs0 = do
    (!x1, !bs1) <- readMayBS bs0
    (!x2, !bs2) <- readMayBS bs1
    Just ((x1, x2), bs2)

instance (ReadBS a1, ReadBS a2, ReadBS a3) => ReadBS (a1, a2, a3) where
  {-# INLINE convertBS #-}
  convertBS !bs0 =
    let (!a1, !bs1) = readBS (BS.dropWhile isSpace bs0)
        (!a2, !bs2) = readBS (BS.dropWhile isSpace bs1)
        !a3 = convertBS (BS.dropWhile isSpace bs2)
     in (a1, a2, a3)
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS !bs0 = do
    (!x1, !bs1) <- readMayBS bs0
    (!x2, !bs2) <- readMayBS bs1
    (!x3, !bs3) <- readMayBS bs2
    Just ((x1, x2, x3), bs3)

-- instance (ReadBS a1, ReadBS a2, ReadBS a3, ReadBS a4) => ReadBS (a1, a2, a3, a4) where
--   {-# INLINE convertBS #-}
--   convertBS !bs0 =
--     let (!a1, !bs1) = readBS (BS.dropWhile isSpace bs0)
--         (!a2, !bs2) = readBS (BS.dropWhile isSpace bs1)
--         (!a3, !bs3) = readBS (BS.dropWhile isSpace bs2)
--         !a4 = convertBS (BS.dropWhile isSpace bs3)
--      in (a1, a2, a3, a4)
--   {-# INLINE readBS #-}
--   readBS = fromJust . readMayBS
--   {-# INLINE readMayBS #-}
--   readMayBS !bs0 = do
--     (!x1, !bs1) <- readMayBS bs0
--     (!x2, !bs2) <- readMayBS bs1
--     (!x3, !bs3) <- readMayBS bs2
--     (!x4, !bs4) <- readMayBS bs3
--     Just ((x1, x2, x3, x4), bs4)

-- | Parses one line via the `ReadBS` class.
auto :: (ReadBS a) => IO a
auto = convertBS <$> BS.getLine

{-- Tuple --}

instance (Num a) => Num (a, a) where
  (x1, x2) + (y1, y2) = (x1 + y1, x2 + y2)
  (x1, x2) - (y1, y2) = (x1 - y1, x2 - y2)
  (x1, x2) * (y1, y2) = (x1 * y1, x2 * y2)
  negate (x1, x2) = (negate x1, negate x2)
  abs (x1, x2) = (abs x1, abs x2)
  signum (x1, x2) = (signum x1, signum x2)
  fromInteger n = (fromInteger n, fromInteger n)

filterOnFst :: (a -> Bool) -> [(a, b)] -> [(a, b)]
filterOnFst f = filter (f . fst)

filterOnSnd :: (b -> Bool) -> [(a, b)] -> [(a, b)]
filterOnSnd f = filter (f . snd)

findOnFst :: (Foldable t) => (b1 -> Bool) -> t (b1, b2) -> Maybe (b1, b2)
findOnFst f = find (f . fst)

findOnSnd :: (Foldable t) => (b -> Bool) -> t (a, b) -> Maybe (a, b)
findOnSnd f = find (f . snd)

rotateRight :: (Num b) => (b, a) -> (a, b)
rotateRight (h, w) = (w, -h)
{-# INLINE rotateRight #-}

rotateLeft :: (Num a) => (b, a) -> (a, b)
rotateLeft (h, w) = (-w, h)
{-# INLINE rotateLeft #-}

-- {{{ Debugging
dbg :: (Show a) => a -> ()
dbg = case getDebugEnv of
  Just _ -> (`traceShow` ())
  Nothing -> const ()

getDebugEnv :: Maybe String
getDebugEnv = unsafePerformIO (lookupEnv "DEBUG")
{-# NOINLINE getDebugEnv #-}
-- }}}