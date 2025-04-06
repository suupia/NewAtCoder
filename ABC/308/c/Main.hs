{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Ratio
import Data.Ord qualified as Ord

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
  abPairs <- replicateM n $ do
    [a, b] <- getInts
    pure (a, b)
  let succRates = map (\(a, b) -> a % (a + b)) abPairs
  let ans = sortBy (\(r, i) (r', i') -> compare r' r <> compare i i') $ zip succRates [1..]
  putStrLn $ unwords $ map (show . snd) ans
