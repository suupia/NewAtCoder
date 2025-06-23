{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IO
import Data.Array.Unboxed
import Data.Array.IArray
import Data.Array.ST

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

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

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

gridNeighbors :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)]
gridNeighbors grid (y, x) = filter isPassable neighbors
  where
    isPassable (ny, nx) = inRange (bounds grid) (ny, nx) && grid ! (ny, nx) == '#'
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir8]
    dir8 = [(0, 1), (0, -1), (1, 0), (-1, 0), (1, 1), (-1, 1), (1, -1), (-1, -1)]

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((0, 0), (h - 1, w - 1))
  let sensors = [(i, j) | i <- [0 .. h - 1], j <- [0 .. w - 1], grid ! (i, j) == '#']
  initGrid <- newListArray ((0, 0), (h - 1, w - 1)) (repeat 0) :: IO (IOUArray (Int, Int) Int)

  let dist = bfs (gridNeighbors grid) 0 ((0, 0), (h - 1, w - 1)) [(s, 1) | s <- sensors] :: UArray (Int, Int) Int
  let !_ = dbg dist

  -- やりたいこと
  -- センサーのある位置を保持する
  -- センサーのある位置からBFSを行い、連結しているセンサーをたどり、センサーのある位置を減らしていく
  -- これをセンサーのある位置がなくなるまで繰り返す。
  -- BFSをする時に、BFSを行った回数で数字を埋めていく
  -- なのでイメージとしては、#が数字に置き換わっていく感じ
  -- 最後にマップの最大の数字を出良くすると、これが、センサーのレン消す成分の個数になるので答え
  --

  print () 
