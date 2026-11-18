module Lib.FenwickTree where

import           Control.Monad.ST
import           Data.Bits
import qualified Data.Vector.Unboxed.Mutable as VUM

{-- Fenwick Tree --}

data FenwickTree s = FenwickTree
  { size :: Int,
    tree :: VUM.MVector s Int
  }

-- | Fenwick Tree を初期化する。
-- | O(n)
newFenwickTree :: Int -> ST s (FenwickTree s)
newFenwickTree n = FenwickTree n <$> VUM.replicate (n + 1) 0

-- | idx 番目の要素に val を加える。
-- | 0-indexed で受け取り、内部で 1-indexed に変換して処理。
-- | O(log n)
addFT :: FenwickTree s -> Int -> Int -> ST s ()
addFT (FenwickTree n v) idx val = go (idx + 1)
  where
    go i
      | i > n = return ()
      | otherwise = VUM.modify v (+ val) i >> go (i + (i .&. (-i)))

-- | 半開区間 [l, r) の和を取得する。
-- | O(log n)
sumFT :: FenwickTree s -> Int -> Int -> ST s Int
sumFT ft l r = (-) <$> prefixSum ft r <*> prefixSum ft l
  where
    -- [0, i) の和を取得
    prefixSum (FenwickTree _ v) i = go i 0
      where
        go 0 acc = return acc
        go j acc = do
          val <- VUM.read v j
          go (j - (j .&. (-j))) (acc + val)
