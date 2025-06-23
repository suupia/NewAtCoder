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

isKaibun :: String -> Bool
isKaibun s = s == reverse s

main :: IO ()
main = do
  s <- getLine
  let n = length s
  let ans = maximum [ length x | i <- [0..n], j <- [0..n], let x = (reverse . take j . reverse) . take i $ s, isKaibun x]
  print ans 
