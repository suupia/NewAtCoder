{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array
import Data.List


getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts
  let initArray = listArray (1, m) (repeat 0) :: Array Int Integer
  xss <- replicateM n getIntegers
  let res = foldl' (\acc xs -> acc // [(i, acc ! i + x) | (i, x) <- zip [1..m] xs]) initArray xss
  let ans = and $ zipWith (<=) (map fromIntegral as) (elems res)
  putStrLn $ if ans then "Yes" else "No"
