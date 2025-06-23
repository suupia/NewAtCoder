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


solve :: String -> [Bool]
solve [] = [True]
solve [x] = [True]
solve (x:y:xs) = if x > y then True : solve (y:xs) else False : solve (y:xs)

main :: IO ()
main = do
  n <- getLine
  let ans = and $ solve n
  putStrLn $ if ans then "Yes" else "No"
