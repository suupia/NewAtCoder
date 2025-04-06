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
  ss <- getInts
  let c1 = ss == sort ss
  let c2 = all (\x -> 100 <= x && x <= 675) ss
  let c3 = all (\x -> x `mod` 25 == 0) ss
  let ans = if c1 && c2 && c3 then "Yes" else "No"
  putStrLn ans 
