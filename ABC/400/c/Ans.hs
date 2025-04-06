{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

binarySearch :: (Integral a) => (a -> Bool) -> a -> a
binarySearch f n = go 0 n
  where
    go l r
      | l + 1 == r = l
      | otherwise =
        let m = (l + r) `div` 2
        in if f m
              then go m r
              else go l m

main :: IO ()
main = do
  [n] <- getIntegers
  let tCount = binarySearch (\m -> m * m * 2 <= n) n
  let uCount = binarySearch (\m -> m * m * 4 <= n) n
  print $ tCount + uCount
