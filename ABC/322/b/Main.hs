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

isPrefix s t = take (length s) t == s

isSuffix s t = drop (length t - length s) t == s

main :: IO ()
main = do
  [n, m] <- getInts
  s <- getLine
  t <- getLine
  let ans = case () of
        _ | isPrefix s t && isSuffix s t -> 0
          | isPrefix s t -> 1
          | isSuffix s t -> 2
          | otherwise -> 3 
  print ans 
