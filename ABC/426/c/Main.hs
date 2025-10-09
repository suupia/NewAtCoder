{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import qualified Data.IntMap.Strict    as M
import           Data.Maybe
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, q] <- getInts
  xys <- replicateM q getInts
  let initMap = M.fromList [(i, 1) | i <- [1 .. n]]
  let !_ = dbg initMap
  let f [] countMap visited = []
      f (xy : xys) countMap visited = updatedCnt : f xys nextMap' nxVisited
        where
          [x, y] = xy
          visitedLength = length visited
          nxVisited = if x < visitedLength then visited else visited ++ [visitedLength + 1 .. visitedLength + x - visitedLength]
          updatedCnt = sum [cnt | i <- nxVisited, let cnt = M.findWithDefault 0 i countMap]
          nextMap = M.insertWith (+) y updatedCnt countMap 
          nextMap' = foldl' (\acc i -> M.insert i 0 acc) nextMap nxVisited
  let ans = f xys initMap []
  let !_ = dbg ans
  mapM_ print ans
