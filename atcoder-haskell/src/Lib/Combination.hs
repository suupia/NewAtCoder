module Lib.Combination where

import qualified Data.Vector.Unboxed as VU
import           Lib.ModInt

-- | 階乗と階乗の逆元を保持するテーブル
data CombiTable = CombiTable
  { fact :: VU.Vector Int
  , inv :: VU.Vector Int
  }

-- | 0 から n までの階乗テーブルおよび階乗の逆元テーブルを O(N) で構築する関数
--- 
-- 【計算の流れ】
-- 1. fact: 0! から n! までの階乗を前から順に計算 (scanl')
-- 2. lastInv: フェルマーの小定理を用いて (n!)^(-1) を 1 回だけ O(log p) で計算
-- 3. inv: ((k-1)!)^(-1) = (k!)^(-1) * k という関係式を使い、後ろから逆元テーブルを O(n) で構築 (scanr')- | テーブルの構築 O(N)
newCombiTable :: Int -> CombiTable
newCombiTable n =
  let f = VU.scanl' (\acc i -> (acc * i) `mod` modVal) 1 (VU.fromList [1..n])
      -- フェルマーの小定理で (n!) の逆元を求める
      lastInv = getModInt $ invMod (ModInt (VU.last f))
      ifact = VU.scanr' (\i acc -> (acc * i) `mod` modVal) lastInv (VU.fromList [1..n])
  in CombiTable f ifact

-- | 組み合わせ nCr mod modVal の計算 O(1)
-- nCr = n! / (r! * (n-r)!) = fact[n] * inv[r] * inv[n-r] mod modVal
nCr :: CombiTable -> Int -> Int -> Int
nCr table n r
  | r < 0 || r > n = 0
  | otherwise =
      let factN = fact table VU.! n
          invactR = inv table VU.! r
          invactNR = inv table VU.! (n - r)
      in (factN * ((invactR * invactNR) `mod` modVal)) `mod` modVal
