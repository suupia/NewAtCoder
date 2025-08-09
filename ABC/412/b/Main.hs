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

filterFront :: String -> String
filterFront [] = []
filterFront [x] = []
filterFront (x:y:xs) = if isUpper y
  then x : filterFront (y:xs)
  else filterFront (y:xs)

main :: IO ()
main = do
  s <- getLine
  t <- getLine
  let res = filterFront s
  let ans = all (`elem` t) res
  putStrLn $ if ans then "Yes" else "No"
