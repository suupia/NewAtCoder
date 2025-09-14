{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getStrings :: IO [String]
getStrings = map BS.unpack . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  ss <- replicateM n getLine
  line <- getStrings
  let x = read $ head line :: Int
  let y = line !! 1 
  let ans = ss !! (x - 1) == y
  putStrLn $ if ans then "Yes" else "No"
