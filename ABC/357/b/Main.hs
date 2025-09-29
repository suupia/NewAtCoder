{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Char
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
  let upperCount = length $ filter isUpper s
      lowerCount = length s - upperCount
      ans = if upperCount > lowerCount then map toUpper s else map toLower s
  putStrLn ans
