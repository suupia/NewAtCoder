{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 整数の平方根を求める関数
sqrtInteger :: Integer -> Integer
sqrtInteger n = floor $ sqrt $ fromIntegral n

-- 二次方程式 ax^2 + bx + c = 0 の正の方の解 (切り捨て) を求める
solvePositive :: Integer -> Integer -> Integer -> Integer
solvePositive a b c = 
  let disc = b*b - 4*a*c
      sd   = floor $ sqrt (fromIntegral disc)
  in (- b + fromIntegral sd) `div` (2 * a)

-- 二次方程式 ax^2 + bx + c = 0 の負の方の解 (切り捨て) を求める
solveNegative :: Integer -> Integer -> Integer -> Integer
solveNegative a b c = 
  let disc = b*b - 4*a*c
      sd   = floor $ sqrt (fromIntegral disc)
  in (- b - fromIntegral sd) `div` (2 * a)

-- 整数 n の約数ペア (d, n/d) を列挙する
divisors :: Integer -> [(Integer, Integer)] 
divisors n = [(i, n `div` i) | i <- [1..sqrtInteger n], n `mod` i == 0]

-- exist n k で, 与えた k について「x^3 - y^3 = n」を満たす (x,y) が存在するかざっくり判定
exist :: Integer -> Integer -> Bool
exist n k =
     ((-3) * k ^ 4 + 12 * k * n >= 0)
  && (k >= 2 || 3 * k - 3 * k ^ 2 + k ^ 3 - n <= 0)
  && ((k ^ 3 - n) `mod` (3 * k) == 0)
  && valid n k

-- valid n k で、(k^3 - n) mod (3*k) に対して何らかの条件をかけている(元のコードをそのまま)
valid :: Integer -> Integer -> Bool
valid n k = not $ null 
  [0 
  | (x, y) <- divisors ((k ^ 3 - n) `mod` (3 * k))
  , x + y == k
  ]

main :: IO ()
main = do
  n <- getInteger
  -- ここを修正: 「k^3 ≤ n」を満たす k を列挙する
  let ks = takeWhile (\k -> k^3 <= n) [1..]
  -- ざっくり判定を通る k だけを残す
  let ks' = filter (exist n) ks

  if null ks' then
    print (-1)
  else do
    -- 二次方程式の解から x,y を実際に作ってみる
    let xys = 
          [ (x, y)
          | k <- ks'
          , let cVal = (k ^ 3 - n) `div` (3 * k)  -- 二次方程式の定数項
          , x <- [ solvePositive 1 (-k) cVal
                  , solveNegative 1 (-k) cVal
                  ]
          , let y = x - k
          , x >= 1
          , y >= 1
          ]
    if null xys then
      print (-1)
    else do
      let (x, y) = head xys
      putStrLn $ unwords $ map show [x, y]
