{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray
import Data.Ord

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

toInt :: [Integer] -> Integer
toInt [] = 0
toInt xs = foldl' (\acc x -> acc * 10 + x) (0 :: Integer) xs

main :: IO ()
main = do
  [k] <- getInts
  let likeNums = [ map (sortOn Down) $ combinations i [0 .. 9] | i <- [1 .. 10] ]
  let nums = concatMap (map toInt) likeNums
  let sorted = sort nums
  let sorted' = listArray (0, length sorted - 1) sorted :: Array Int Integer
  let ans = sorted' ! k
  print ans
