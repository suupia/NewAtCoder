module Lib.ModInt where

import           Data.Ratio (denominator, numerator)

-- | mod m の演算を自動で行う型
newtype ModInt = ModInt {getModInt :: Int}
  deriving (Eq, Ord, Show)

modVal :: Int
modVal = 998244353

instance Num ModInt where
  (ModInt a) + (ModInt b) = ModInt $ (a + b) `mod` modVal
  (ModInt a) * (ModInt b) = ModInt $ (a * b) `mod` modVal
  (ModInt a) - (ModInt b) = ModInt $ (a - b + modVal) `mod` modVal
  fromInteger n = ModInt $ fromIntegral (n `mod` fromIntegral modVal)

  -- 以下の3つは通常 ModInt では使わないため minimal 実装
  abs = id
  signum _ = 1

instance Fractional ModInt where
  -- 割り算 a / b は a * (b の逆元) として計算
  (ModInt a) / (ModInt b) = ModInt a * invMod (ModInt b)
  fromRational r = fromInteger (numerator r) / fromInteger (denominator r)

-- フェルマーの小定理に基づく逆元計算 (modVal が素数の場合)
-- a^(modVal-2) mod modVal
invMod :: ModInt -> ModInt
invMod (ModInt a) = powMod a (modVal - 2)

powMod :: Int -> Int -> ModInt
powMod _ 0 = ModInt 1
powMod a n
  | even n = let res = powMod a (n `div` 2) in res * res
  | otherwise = ModInt a * powMod a (n - 1)
