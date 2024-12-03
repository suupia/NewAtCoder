{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)
import           Data.Array.Unboxed

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

findArrayIndices :: (IArray a e, Ix i) => (e -> Bool) -> a i e -> [i]
findArrayIndices predicate as = [i | (i, e) <- assocs as, predicate e]
{-# INLINE findArrayIndices #-}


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


{-- Main --}

distance :: (Int, Int) -> (Int, Int) -> Int
distance (x, y) (x', y') = (x - x') ^ (2 :: Int) + (y - y') ^ (2 :: Int)

isSquare :: [(Int, Int)] -> Bool
isSquare vs = do
  let [d1, d2, d3, d4, d5, d6] = sort [distance a b | (a, b) <- comb2 vs]
  let cond1 = d1 == d2 && d2 == d3 && d3 == d4 -- 全ての辺の長さが等しい
      cond2 = d5 == d6 -- 対角線の長さが等しい
  cond1 && cond2

main :: IO ()
main = do
  grid <- getCharGrid ((1, 1), (9, 9))

  let vs = findArrayIndices (== '#') grid
      res = [1 :: Int | [a, b, c, d] <- combinations 4 vs, isSquare [a, b, c, d]]

  print $ sum res