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
  [n, l, r] <- getInts
  s <- getLine
  let ans = and [ok | (a, i) <- zip s [1..], let ok = a == 'o' , l <= i && i <= r]
  putStrLn $ if ans then "Yes" else "No"
