{-# LANGUAGE CPP #-}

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

main :: IO ()
main = do
  [n, l, r] <- getInts
  s <- getLine
  let ans = all ((== 'o') . (s !!). pred) [l .. r]
  putStrLn $ if ans then "Yes" else "No"
