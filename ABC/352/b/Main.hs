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
  t <- getLine
  let t' = zip t [1..]
  let f ((ch, i): ts) (r:remain) = if ch == r then i : f ts remain else f ts (r:remain)
      f [] _ = []
  let ans = f t' s
  putStrLn $ unwords $ map show ans
