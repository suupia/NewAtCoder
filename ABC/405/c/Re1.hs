{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Vector qualified as V

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  as <- getIntegers
  let ss = scanl' (+) 0 as
  let !_ = dbg ("as", as, "ss", ss)
  let as' = V.fromList as :: V.Vector Integer
  let !_ = dbg ("as'", as')
  let ss' = V.fromList ss :: V.Vector Integer
  let !_ = dbg ("as'", as', "ss'", ss')
  let !_ = dbg (as' V.! 0, ss' V.! 0)
  let ans = sum [as' V.! i * (ss' V.! (i + 1) - as' V.! i) | i <- [0..n-1]]
  print ans
