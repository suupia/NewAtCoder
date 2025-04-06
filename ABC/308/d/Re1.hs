{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed (UArray)
import Data.Array.ST
import Data.Array.IArray

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

bfs :: (Ix v) => UArray v Char -> (v -> Char -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfs grid nextVs initDist b v0s = runSTUArray $ do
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
      us <- filterM (fmap (== initDist) . readArray dist) (nextVs v (grid ! v))
      -- Set the distances of the unvisited vertices
      forM_ us $ \u -> do
        writeArray dist u (d + 1)
      aux (queue ++ us) dist


nextSnuke :: Char -> Char
nextSnuke c = case c of 
  's' -> 'n'
  'n' -> 'u'
  'u' -> 'k'
  'k' -> 'e'
  'e' -> 's'
  _ -> '_' 
 

gridNeighbors :: UArray (Int, Int) Char -> (Int, Int) -> Char -> [(Int, Int)]
gridNeighbors grid (y, x) cur = filter isPassable neighbors
  where
    isPassable (ny, nx) = inRange (bounds grid) (ny, nx) && grid ! (ny, nx) == nextSnuke cur
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir4]
    dir4 = [(0, 1), (0, -1), (1, 0), (-1, 0)]

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))
  let start = (1, 1)
      end = (h, w)
      distArray = bfs grid (gridNeighbors grid) maxBound ((1, 1), (h, w)) [(start, 0)]
      dist = distArray ! end 
      ans = if dist == maxBound then "No" else "Yes"
  putStrLn ans 
