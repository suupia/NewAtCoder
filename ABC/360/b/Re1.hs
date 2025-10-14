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

main :: IO ()
main = do
  [s, t] <- words <$> getLine
  let lenS = length s
  let xs = [ [s !! (w * i + k) | i <- [0 .. 100],  w * i + k < lenS] | w <- [1 .. lenS-1], k <- [0 .. w - 1]]
  let ans = t `elem` xs
  putStrLn $ if ans then "Yes" else "No"
