module Lib.Number where

import           Control.Monad
import qualified Data.Array.IArray  as A
import           Data.Array.ST
import           Data.Array.Unboxed (UArray)
import           Data.Foldable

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

-- | Convert a number into its digits in a given base (most significant digit first)
digitsInBase :: Int -> Int -> [Int]
digitsInBase _ 0 = [0]
digitsInBase base n = go n []
  where
    b = base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (r : acc)

-- | Convert a list of digits in a given base (most significant digit first) into a number
fromDigitsInBase :: (Foldable t, Num a) => a -> t a -> a
fromDigitsInBase base = foldl' (\acc i -> acc * base + i) 0
