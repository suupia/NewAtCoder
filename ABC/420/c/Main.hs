{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import           Data.Array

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
  [n, q] <- getInts
  as <- getIntegers
  bs <- getIntegers
  queries <- replicateM q getLine
  let aList = listArray (1, n) as :: Array Int Integer
      bList = listArray (1, n) bs :: Array Int Integer
      initResult = sum $ zipWith min as bs
      !_ = dbg ("initResult", initResult)
  foldM_ (\acc (query :: String) -> do
    let queryType = head query 
    let !_ = dbg ("before read", tail . words $ query)
    let [x, v] = map ( (read :: String -> Int)) $ tail $ words query
    let !_ = dbg ("queryType", queryType, "x", x, "v", v)
    case queryType of
      'A' -> do
        let nextResult = acc + (min (fromIntegral v) (bList ! x) - min (aList ! x) (bList ! x))
        print nextResult
        return nextResult
      'B' -> do
        let nextResult = acc + (min (fromIntegral v) (aList ! x) - min (bList ! x) (aList ! x))
        print nextResult
        return nextResult
    ) initResult queries
  let !_ = dbg n
  return () 
