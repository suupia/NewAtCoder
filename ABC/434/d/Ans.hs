{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}

import           Control.Monad
import           Control.Monad.ST
import           Control.Monad.State
import qualified Data.Array.IArray            as A
import           Data.Array.Unboxed           (UArray)
import           Data.Array.ST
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

shiftGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> (Int, Int) -> UArray (Int, Int) e
shiftGrid grid (s, t) =
  A.listArray bnds [grid A.! (loop rMin rMax i s, loop cMin cMax j t) | i <- [rMin .. rMax], j <- [cMin .. cMax]]
  where
    bnds@((rMin, cMin), (rMax, cMax)) = A.bounds grid
    loop low high curr shift =
      let len = high - low + 1
          offset = curr - low
       in low + ((offset + shift) `mod` len)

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

-- 畳み込みDP (Arrayリセット)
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

--- {{{ Primes

-- 上限 m までの素数をリストで返す
primes :: Int -> [Int]
primes m = 2 : [i * 2 + 1 | (i, True) <- A.assocs $ sieveUA m]

-- 内部的なふるい関数（奇数のみを扱う最適化済み）
sieveUA :: Int -> UArray Int Bool
sieveUA top = runSTUArray $ do
    let m = (top - 1) `div` 2
        r = floor . sqrt $ fromIntegral top + 1
    
    -- 全てTrue（素数候補）で初期化
    sieve <- newArray (1, m) True
    
    -- ふるい落とし処理
    forM_ [1 .. r `div` 2] $ \i -> do
        isPrime <- readArray sieve i
        when isPrime $ do
            -- 2*i*(i+1) は (2i+1)^2 に対応するインデックス
            -- 2*i+1 は (2i+1)*2 に対応するステップ（奇数倍のみ）
            forM_ [2 * i * (i + 1), 2 * i * (i + 2) + 1 .. m] $ \j -> do
                writeArray sieve j False
    return sieve

-- }}}

-- {{{ Debug

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- }}}

-- 名前衝突を避けるために modifyArr に変更
modifyArr :: (MArray a e m, Ix i) => a i e -> i -> (e -> e) -> m ()
modifyArr arr i f = do
  v <- readArray arr i
  writeArray arr i (f v)

main :: IO ()
main = do
  [n] <- getInts
  -- 各行が[u, d, l, r]
  rawInputs <- replicateM n getInts

  -- グリッドのサイズ定義
  let limit = 2025
      bounds = ((0, 0), (limit, limit))
      
      -- 入力にIndex(k)を付与: (k, [u, d, l, r])
      inputs = zip [1..] rawInputs

  -- 1. 被覆数グリッド (A) の構築 (imos法)
  let gridA = runSTUArray $ do
        arr <- newArray bounds 0
        
        -- 差分更新
        forM_ inputs $ \(_, inputRow) -> do
          case inputRow of
            [u, d, l, r] -> do
                let d' = d + 1
                    r' = r + 1
                modifyArr arr (u, l) (+1)
                modifyArr arr (u, r') (subtract 1)
                modifyArr arr (d', l) (subtract 1)
                modifyArr arr (d', r') (+1)
            _ -> error $ "Input format error! Expected 4 ints (u d l r), but got: " ++ show inputRow

        -- 2次元累積和 (横方向)
        forM_ [0..limit] $ \i -> do
          forM_ [1..limit] $ \j -> do
            prev <- readArray arr (i, j - 1)
            modifyArr arr (i, j) (+ prev)
            
        -- 2次元累積和 (縦方向)
        forM_ [1..limit] $ \i -> do
          forM_ [0..limit] $ \j -> do
            prev <- readArray arr (i - 1, j)
            modifyArr arr (i, j) (+ prev)
            
        return arr
      -- 型注釈はここに書くか、Haskellの推論に任せる
      -- gridA :: UArray (Int, Int) Int

  -- 2. ID和グリッド (B) の構築 (imos法)
  let gridB = runSTUArray $ do
        arr <- newArray bounds 0
        
        -- 差分更新 (重みをkにする)
        forM_ inputs $ \(k, inputRow) -> do
          case inputRow of
            [u, d, l, r] -> do
                let d' = d + 1
                    r' = r + 1
                modifyArr arr (u, l) (+k)
                modifyArr arr (u, r') (subtract k)
                modifyArr arr (d', l) (subtract k)
                modifyArr arr (d', r') (+k)
            _ -> return ()

        -- 2次元累積和 (Aと同様)
        forM_ [0..limit] $ \i -> do
          forM_ [1..limit] $ \j -> do
            prev <- readArray arr (i, j - 1)
            modifyArr arr (i, j) (+ prev)
            
        forM_ [1..limit] $ \i -> do
          forM_ [0..limit] $ \j -> do
            prev <- readArray arr (i - 1, j)
            modifyArr arr (i, j) (+ prev)
            
        return arr

  -- 3. 集計
  let counts = runSTUArray $ do
        cnt <- newArray (0, n) 0
        
        forM_ [0..limit] $ \i -> do
          forM_ [0..limit] $ \j -> do
            let coverage = gridA A.! (i, j)
            if coverage == 0
              then modifyArr cnt 0 (+1)
              else when (coverage == 1) $ do
                let cloudId = gridB A.! (i, j)
                when (cloudId >= 1 && cloudId <= n) $
                    modifyArr cnt cloudId (+1)
        return cnt
      -- counts :: UArray Int Int

  let zeroCount = counts A.! 0
  
  -- 4. 出力構築
  let result = foldr (\k acc -> 
        BSB.intDec (zeroCount + counts A.! k) <> BSB.char7 '\n' <> acc
        ) mempty [1..n]
  
  BSL.putStr (BSB.toLazyByteString result)
