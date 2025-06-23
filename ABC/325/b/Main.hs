{-# LANGUAGE CPP #-}
import Control.Monad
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


canAttend x t = inFunc t
  where
    start = (9 + x) `mod` 24
    end = (18 + x) `mod` 24
    inFunc = if start < end
              then \t -> start <= t && t < end
              else \t -> start <= t || t < end

main :: IO ()
main = do
  [n] <- getInts
  wxs <- replicateM n $ do
    [w, x] <- getInts
    return (w, x)
  let ans = maximum [sum [w | (w, x) <- wxs, canAttend x t] | t <- [0..24]]
  print ans
