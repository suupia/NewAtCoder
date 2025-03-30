{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

ranking :: [((Int, Int), Int)] -> Int -> Int -> [(Int, Int)]
ranking [] _ _ = []
ranking (((score, i), rank) : rest) beforeScore beforeRank = if score == beforeScore
  then (i, beforeRank) : ranking rest score beforeRank
  else (i, rank) : ranking rest score rank

main :: IO ()
main = do
  [n] <- getInts
  ps <- getInts
  let ps' = sortBy (\(a, _) (b, _) -> compare b a) $ zip ps [1..]
  let !_ = dbg ps'
  let ranked = zip ps' [1..]
  let !_ = dbg ranked
  let ranking' = ranking ranked 0 0
  let !_ = dbg ranking'
  let sorted = sortBy (\(a, _) (b, _) -> compare a b) ranking'
  let !_ = dbg sorted
  mapM_ (print . snd) sorted
