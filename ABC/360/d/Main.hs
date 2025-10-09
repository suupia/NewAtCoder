{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Vector qualified as V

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
  [n, t] <- getIntegers
  s <- getLine
  xs <- getIntegers
  let infos = zip s xs
  let !_ = dbg n
  let ls = V.fromList infos
  let !_ = dbg ls
  let ls' = V.map (\(ch, x) -> if ch == '1' then x else 0) ls
  let !_ = dbg ls'
  return () 
