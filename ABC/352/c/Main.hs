{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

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
  [n] <- getInts
  infos <- replicateM n $ do
    [a, b] <- getIntegers
    return (a, b)
  let temp = sum $ map fst infos
  let x = maximum $ map (\(a, b) -> b - a) infos
  let ans = temp + x
  print ans
