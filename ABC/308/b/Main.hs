{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Maybe

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getWords :: IO [BS.ByteString]
getWords = BS.words <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts
  cs <- getWords 
  ds <- getWords
  ps <- getInts
  let priceList = zip ds (tail ps)
  let !_ = dbg priceList
  let ans = sum [ fromMaybe (head ps) $ lookup d priceList | d <- cs ]
  print ans
