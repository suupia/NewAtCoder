{-# LANGUAGE CPP #-}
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

nand :: Int -> Int -> Int
nand x y = if x == 1 && y == 1 then 0 else 1

calcDiff :: [Int] -> [Int] -> [Int]
calcDiff [] _ = []
calcDiff [a0] [b0] = (b0 - a0) : [] 
calcDiff (a0:a1:as) (b0:b1:bs) = ((b0 + b1) - (a0 + a0 `nand` a1)) : calcDiff (a1:as) (b1:bs) 

main :: IO ()
main = do
  [n] <- getInts
  ss <- getLine
  let as = map (\c -> ord c - ord '0') ss
  let bs = scanl nand (head as) (tail as) 
  let acc = scanl (+) 0 bs
  let diffs = calcDiff as bs
  let subs = zipWith (+) acc diffs
  let ans = (sum bs) * n - sum subs
  let !_ = dbg (as, bs, acc, diffs, subs)
  print ans 
