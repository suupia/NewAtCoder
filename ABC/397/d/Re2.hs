{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Debug.Trace           (traceShow)

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

sqrtInteger :: Integer -> Integer
sqrtInteger n = floor $ sqrt $ fromIntegral n

solvePositive :: Integer -> Integer -> Integer -> Integer
solvePositive a b c = (-b + sqrtInteger (b ^ 2 - 4 * a * c)) `div` (2 * a)

solveNegative :: Integer -> Integer -> Integer -> Integer
solveNegative a b c = (-b - sqrtInteger (b ^ 2 - 4 * a * c)) `div` (2 * a)

main :: IO ()
main = do
  n <- getInteger
  let dmax = floor (fromIntegral n ** (1 / 3))
      ds = [1 .. dmax]
      sols =
        [ (k + d, k)
          | d <- ds,
            n `mod` d == 0,
            let m = n `div` d,
            let k = solvePositive 3 (3 * d) (d * d - m),
            k > 0,
            3 * k * k + 3 * d * k + (d * d - m) == 0
        ]
          ++ [ (k + d, k)
               | d <- ds,
                 n `mod` d == 0,
                 let m = n `div` d,
                 let k = solveNegative 3 (3 * d) (d * d - m),
                 k > 0,
                 3 * k * k + 3 * d * k + (d * d - m) == 0
             ]
  if null sols
    then print (-1)
    else do
      let (x, y) = head sols
      putStrLn $ unwords $ map show [x, y]
