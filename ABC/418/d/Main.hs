{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List (foldl')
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
  [n] <- getInts
  s <- getLine
      -- 状態 (even, odd, ans)
  let step :: (Integer, Integer, Integer) -> Char -> (Integer, Integer, Integer)
      step (e, o, cur) c
        | c == '0'  = let e' = o
                          o' = e + 1
                       in (e', o', cur + e')
        | otherwise = let e' = e + 1
                          o' = o
                       in (e', o', cur + e')

      (_, _, ans) = foldl' step (0, 0, 0) s

  print ans
