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

solve :: IO ()
solve = do
  s <- getLine
  let allABC = all (`elem` "ABC") s
      sameWithSort = sort s == s
      ans = if allABC && sameWithSort
            then "Yes"
            else "No"
  putStrLn ans

main :: IO ()
main = do
  solve

