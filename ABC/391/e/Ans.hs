{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

majority :: [(Int, Int)] -> (Int, Int) 
majority [(b1, c1), (b2, c2), (b3, c3)] = 
  let count0 = length $ filter (== 0) [b1, b2, b3]
      count1 = length $ filter (== 1) [b1, b2, b3]
      next = if count0 > count1 then 0 else 1
      maxCount = max count0 count1
      nextS = filter ((== next) . fst) [(b1, c1), (b2, c2), (b3, c3)]
      changeCount = if maxCount == 3 then 2 else 1
      sortedNextS = sortOn snd nextS
      nextCost = sum $ take changeCount $ map snd sortedNextS
  in (next, nextCost)
majority _ = error "invalid input"


process :: [(Int, Int)] -> [(Int, Int)]
process [] = []
process (a1 : a2 : a3 : as) = majority [a1, a2, a3] : process as 
process _ = []
 
recursiveProcess :: [(Int, Int)] -> [(Int, Int)]
recursiveProcess as
    | length as == 1 = as
    | otherwise = recursiveProcess (process as)
        where !_ = dbg as

main :: IO ()
main = do 
  n <- getInt
  input <- getLine  
  let as = map (\a -> (digitToInt a, 1)) input
  let !_ = dbg ("as", as) 
  let ans = snd $ head $ recursiveProcess as
  print ans 

