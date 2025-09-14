{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  s <- getLine
  let ans = case () of
        _ | s == "red" -> "SSS"
          | s == "blue" -> "FFF"
          | s == "green" -> "MMM"
          | otherwise -> "Unknown" 
  putStrLn ans
