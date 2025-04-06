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

solve :: String -> Int -> Int -> Int -> Int
solve [] zero one ans = ans + one
solve (a:as) zero one ans
  | a == '0' = solve as 1 (zero + one) (ans + one)
  | a == '1' = solve as one (zero + 1) (ans + one)
  | otherwise = zero + one

main :: IO ()
main = do
  [n] <- getInts
  s <- getLine
  print $ solve s 0 0 0
