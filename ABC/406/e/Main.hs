{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Combinations --}

combinations :: Int -> [a] -> [[a]]
combinations _ [] = []
combinations n as@(_ : xs)
  | n == 0 = [[]]
  | n == 1 = map pure as
  | n == l = pure as
  | n > l = []
  | otherwise = run (l - 1) (n - 1) as $ combinations (n - 1) xs
  where
    l = length as

    run :: Int -> Int -> [a] -> [[a]] -> [[a]]
    run m k ys cs
      | m == k = map (ys ++) cs
      | otherwise = case take (m - k + 1) ys of
          (q : qs) -> do
            let dc = product [(m - k + 1) .. (m - 1)] `div` product [1 .. (k - 1)]
            map (q :) cs ++ run (m - 1) k qs (drop dc cs)
          [] -> error "Invalid Case"

comb2 :: [a] -> [(a, a)]
comb2 = map f . combinations 2
  where
    f [a, b] = (a, b)
    f _ = error "assert"

comb n k = comb' n k 1
  where
    comb' n k acc
      | k == 0 = acc
      | otherwise = comb' (n-1) (k-1) (acc * n `div` k)

-- 2^(i+1)に対して、psのi番目のビットを立てる
raisebit :: Int -> [Int] -> [Int]
raiseBit i ps =  

solve n k =
  let i = head [ i | i <- [0..], 2^i <= n && n < 2^(i+1) ]
      !_ = dbg ("i", i)
      a = comb i k 
      !_ = dbg ("a", a)
      b = 0 -- length [ () | ps <- combinations (k-1) [0..i], let x = raisebit i ps, x <= n ]
  in a + b

main :: IO ()
main = do
  [t] <- getInts
  foldM (\_ _ -> do
    [n, k] <- getInts
    let !_ = dbg (n, k)
    let ans = solve n k
    print ans) () [1..t]
