{-# LANGUAGE CPP #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import Data.Array.ST

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)


gridNeighbors :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)]
gridNeighbors grid (y, x) = filter isPassable neighbors
  where
    isPassable (ny, nx) = inRange (bounds grid) (ny, nx) && grid ! (ny, nx) == '.'
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir4]
    dir4 = [(0, 1), (0, -1), (1, 0), (-1, 0)]

{-- BFS --}
-- | Breadth First Search 
-- | === Required Imports:
-- | import Data.Array.Unboxed (UArray)
-- | === Time Complexity:
-- | O(V + E)
bfs :: (Ix v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfs nextVs initDist b v0s = runSTUArray $ do
  dist <- newArray b initDist
  -- Set the initial distances 
  forM_ v0s $ uncurry (writeArray dist)
  -- Manage the queue as a list  
  let initialQueue = [v0 | (v0, _) <- v0s]
  aux initialQueue dist
  return dist
  where
    aux [] _ = return () -- Exit if the queue is empty 
    aux (v : queue) dist = do
      d <- readArray dist v
      -- Enumerate unvisited vertices
      us <- filterM (fmap (== initDist) . readArray dist) (nextVs v)
      -- Set the distances of the unvisited vertices 
      forM_ us $ \u -> do
        writeArray dist u (d + 1)
      aux (queue ++ us) dist


{-- Main --}

main :: IO ()
main = do
  [r, c] <- getInts         -- グリッドのサイズ
  [sy, sx] <- getInts       -- スタート地点
  [gy, gx] <- getInts       -- ゴール地点
  grid <- getCharGrid ((1, 1), (r, c)) -- グリッド情報を取得

  -- BFS を用いて最短経路を計算
  let start = (sy, sx)
      goal = (gy, gx)
      dist = bfs (gridNeighbors grid) (minBound::Int) (bounds grid) [(start, 0)]

  print $ dist ! goal
