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
  [n, q] <- getInts
  as <- getIntegers
  bs <- getIntegers
  queries <- replicateM q getLine
  -- let someString = "A 2 3"
  -- let queryType = head someString
  -- let [x, v] = map (fromJust . (read :: String -> Maybe Int)) $ tail $ words someString
  --
  let some = "3"
  let readResult = read some :: Int
  let !_ = dbg ("readResult", readResult)

  -- let tests = "2 3"
  -- let [x, v] = map (fromJust . (read :: String -> Maybe Int)) $ tail $ words tests
  -- let !_ = dbg ( "x", x, "v", v)

  let !_ = dbg n
  return () 
