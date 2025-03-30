{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IArray
import           Data.Array.IO
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- sub :: IO ()
-- sub = do
--   [n] <- getInts
--   as <- getInts
--   -- let xs = listArray (0, n+1) $ 0 : as ++ [0] :: UArray Int Int
--   xs <- newListArray (0, n + 1) $ 0 : as ++ [0] :: IO (IOUArray Int Int)
--   counter <-
--     foldM
--       ( \acc i -> do
--           x0 <- readArray xs i
--           x1 <- readArray xs (i + 1)
--           x2 <- readArray xs (i + 2)
--           x3 <- readArray xs (i + 3)
--           if x0 == x1 || x1 == x2 || x2 == x3
--             then do
--               writeArray xs (i + 1) (x1 + 1)
--               return (acc + 1)
--             else return acc
--       )
--       0
--       [0 .. n - 2]
--   let !_ = dbg counter
--   print ()

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

sortPair :: Ord a => (a, a) -> (a, a)
sortPair (a, b) = if a < b then (a, b) else (b, a)

eraseSame [] = []
eraseSame [x] = [x]
eraseSame (x:y:xs) = if x == y then eraseSame (y:xs) else x : eraseSame (y:xs)

eraseSortSame [] _ = []
eraseSortSame [x] _ = [x]
eraseSortSame (x:y:xs) erased = if flip x  == y && not erased then eraseSortSame (y:xs) True else x : eraseSortSame (y:xs) False
    where flip (a, b) = (b, a)

sub :: IO ()
sub = do
  [n] <- getInts
  as <- getInts
  let xs = zip as (tail as)
  let xs' = eraseSortSame xs False
  let sorted = map sortPair xs'
  let !_ = dbg ("xs", xs)
  let !_ = dbg ("xs'", xs')
  let !_ = dbg ("sorted", sorted)
  let rles = rle . sort $ sorted 
  let !_ = dbg rles
  let ans = length . filter ((== 2) . snd) $ rles
  print ans


-- sub :: IO ()
-- sub = do
--   [n] <- getInts
--   as <- getInts
--   let sames = length . filter (uncurry (==)) $ zip as (tail as)
--   let !_ = dbg sames 
--   let ans = (n - sames) * (n - sames -1) `div` 2 
--   let !_ = dbg ("n -sames", n - sames, "sames", sames, "ans", ans) 
--   print ans 

main :: IO ()
main = do
  [t] <- getInts
  replicateM_ t sub
