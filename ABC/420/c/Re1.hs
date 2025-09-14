{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import           Data.Array
import           Data.Array.IO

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
  aList <- newListArray (1, n) as :: IO (IOArray Int Integer)
  bList <- newListArray (1, n) bs :: IO (IOArray Int Integer)
  let initResult = sum $ zipWith min as bs
      !_ = dbg ("initResult", initResult)
  foldM_ (\acc (query :: String) -> do
    let queryType = head query 
    let !_ = dbg ("before read", tail . words $ query)
    let [x, v] = map ( (read :: String -> Int)) $ tail $ words query
    let !_ = dbg ("queryType", queryType, "x", x, "v", v)
    case queryType of
      'A' -> do
        v' <- readArray aList x
        u <- readArray bList x
        let nextResult = acc + (min (fromIntegral v) u - min v' u)
        print nextResult
        writeArray aList x (fromIntegral v)
        return nextResult
      'B' -> do
        v' <- readArray bList x
        u <- readArray aList x
        let nextResult = acc + (min (fromIntegral v) u - min v' u)
        print nextResult
        writeArray bList x (fromIntegral v)
        return nextResult
    ) initResult queries
  let !_ = dbg n
  return () 
