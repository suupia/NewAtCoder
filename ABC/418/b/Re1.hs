{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.List.Extra

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

fillRate :: String -> Double
fillRate t = fromIntegral (x - 2) / fromIntegral (tLen - 2)
  where 
      x = length [() | ch <- t, ch == 't']
      tLen = length t

safeMaximum [] = 0
safeMaximum xs = maximum xs
      

main :: IO ()
main = do
  s <- getLine
  let sLen = length s
  let some = drop 0 . dropEnd (sLen - (2 + 1)) $ s
  let !_ = dbg some
  let ans = safeMaximum [fillRate t | i <- [0..sLen-1], j <- [0..sLen-1], j - i >= 2, s !! i == 't', s !! j == 't', let t = drop i . dropEnd (sLen - (j + 1)) $ s]
  print ans
