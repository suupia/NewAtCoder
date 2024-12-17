{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)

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

manhattanNaighbors :: Int -> (Int, Int) -> [(Int, Int)]
manhattanNaighbors d (r, c) = [(r + i, c + j) | i <- [-d .. d], j <- [- d .. d], abs (i - j) <= d , abs (i + j) <= d]

humidiatedList :: Int -> Int -> Int -> (Int, Int) -> [(Int, Int)]
humidiatedList h w d pos = filter inGrid $ manhattanNaighbors d pos
    where inGrid (i, j) = 1 <= i && i <= h && 1 <= j && j <= w

main :: IO ()
main = do 
  [h, w, d] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))

  let floorIx = [(i, j) | i <- [1..h], j <- [1..w], grid ! (i, j) == '.'] 
  let combFloorIx = comb2 floorIx

  let ans = maximum [ length $ filter (== '.') $ map (grid !) $ nub (humidiatedList h w d (r1, c1) ++ humidiatedList h w d (r2, c2)) | ((r1, c1), (r2, c2)) <- combFloorIx]

  print ans
