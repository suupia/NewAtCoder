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


f n base = if n `mod` base == 0 then f (n `div` base) base else n

main :: IO ()
main = do
  [n] <- getInts
  let after2 = f n 2
      after3 = f after2 3
      ans = after3 == 1 
  putStrLn $ if ans then "Yes" else "No"
