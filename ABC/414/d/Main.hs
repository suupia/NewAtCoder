{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import qualified Data.Set as Set
import Data.Ord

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
  [n, m] <- getInts
  xs <- getIntegers
  let sorted = sort . Set.toList . Set.fromList $ xs
  let !_ = dbg sorted
  let diffs = zipWith (-) (tail sorted) sorted
  let ans = if n <= m then 0 else  sum . drop (m - 1) . sortOn Down $ diffs
  print ans
