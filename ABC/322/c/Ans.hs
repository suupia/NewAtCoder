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
  [n, m] <- getInts
  as <- getInts
  let as' = reverse as
  let f [] i cur =
        if i == n
          then []
          else (cur + 1) : f [] (i + 1) (cur + 1)
      f (x : xs) i cur =
        if i == (n - x)
          then 0 : f xs (i + 1) 0
          else cur + 1 : f (x : xs) (i + 1) (cur + 1)
  let ans = reverse $ f as' 0 0
  mapM_ print ans
