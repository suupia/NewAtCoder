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
  let ans = sHead && sMiddle && sTail
      sHead = head s == '<'
      sMiddle = all ( == '=') (init (tail s))
      sTail = last s == '>'
  putStrLn $ if ans then "Yes" else "No"
