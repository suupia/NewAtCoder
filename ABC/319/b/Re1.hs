{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char (isSpace, intToDigit)
import Data.List (unfoldr)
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
  [n] <- getInts
  let divisors = [j | j <- [1..n], n `mod` j == 0]
      result = [ if null candidates then '-' else intToDigit (minimum candidates)
               | i <- [0..n]
               , let candidates = [j | j <- divisors, i `mod` (n `div` j) == 0]
               ]
  let !_ = dbg result
  putStrLn result
