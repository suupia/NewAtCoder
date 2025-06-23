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
  [n, s, m, l] <- getInts
  let ans = minimum [sv + mv + lv | si <- [0..17], mi <- [0..17], li <- [0..17],
                                  let sv = s * si, let mv = m * mi, let lv = l * li,
                                  6 * si + 8 * mi + 12 * li >= n]
  print ans
