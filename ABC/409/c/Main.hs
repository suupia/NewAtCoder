{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, l] <- getInts
  ds <- getInts
  let poss = scanl (\acc d -> (d + acc) `mod` l) 0 ds :: [Int] 
  let xs = accumArray (+) 0 (0, l - 1) (map (,1) poss) :: Array Int Integer
  let !_ = dbg xs
  let ans = if l `mod` 3 /= 0 
            then 0
            else sum [xs ! i * xs ! (i + m) * xs ! (i + 2 * m) | i <- [0..m - 1]]
              where m = l `div` 3
  print ans 
