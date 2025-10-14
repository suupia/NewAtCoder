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
  s <- getLine
  let ans = (s !! 0 == 'R' && (s !! 1 == 'M' || s !! 2 == 'M')) || (s !! 1 == 'R' && s !! 2 == 'M')
  putStrLn $ if ans then "Yes" else "No"
