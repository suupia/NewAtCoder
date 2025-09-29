{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

modP :: Integer
modP = 998244353

powMod :: Integer -> Integer -> Integer -> Integer
powMod _ 0 m = 1 `mod` m
powMod a b m
  | even b    = let t = powMod a (b `div` 2) m in (t * t) `mod` m
  | otherwise = (a `mod` m * powMod a (b - 1) m) `mod` m

invMod :: Integer -> Integer -> Integer
invMod a p = powMod a (p - 2) p  -- p is prime

digits10 :: Integer -> Int
digits10 x =
  let go !cnt !y
        | y < 10    = cnt
        | otherwise = go (cnt + 1) (y `div` 10)
  in go 1 (max 1 x)

main :: IO ()
main = do
  [n] <- getIntegers
  let k    = digits10 n  -- 桁数
      r    = powMod 10 (toInteger k) modP                 -- r = 10^K mod P
      geom = (powMod r n modP - 1 + modP) `mod` modP      -- r^n - 1
      denomInv = invMod ((r - 1 + modP) `mod` modP) modP  -- (r - 1)^{-1}
      ans  = (n `mod` modP * geom `mod` modP * denomInv) `mod` modP

  print ans
