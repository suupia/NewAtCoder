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

exist n k = 
  ((- 3) * k ^ 4 + 12 * k * n >= 0) 
  && (k >= 2 || 3 * k - 3 * k ^2 + k ^3 - n <= 0)
  && ((k ^ 3 - n) `mod` (3 * k) == 0) 
  && valid n k

sqrtInteger :: Integer -> Integer
sqrtInteger n = floor $ sqrt $ fromIntegral n

solvePositive :: Integer -> Integer -> Integer -> Integer
solvePositive a b c = (- b + sqrtInteger (b ^ 2 - 4 * a * c)) `div` (2 * a)

solveNegative :: Integer -> Integer -> Integer -> Integer
solveNegative a b c = (- b - sqrtInteger (b ^ 2 - 4 * a * c)) `div` (2 * a)

-- 約数を列挙
divisors :: Integer -> [(Integer, Integer)] 
divisors n = [(i, n `div` i) | i <- [1..sqrtInteger n], n `mod` i == 0]

valid n k = not $ null [0 | (x, y) <- divisors ((k ^ 3 - n) `mod` (3 * k)) , x + y == k]

main :: IO ()
main = do
  n <- getInteger
  let ks = takeWhile (<= n) $ map (^ 3) [1..]
  -- let !_ = dbg ks
  let ks' = filter (exist n) ks
  if null ks' then do
    print (-1) 
  else do
    let xys = [(x, y) | k <- ks', let x = solvePositive 1 (- k) ((k ^ 3 - n) `div` (3 * k)), let y = x - k, x >= 1, y >= 1]
              ++ [(x, y) | k <- ks', let x = solveNegative 1 (- k) ((k ^ 3 - n) `div` (3 * k)), let y = x - k, x >= 1, y >= 1]
    if null xys then do
      print (-1)
    else do
      let (x, y) = head xys
      putStrLn $ unwords $ map show [x, y]
