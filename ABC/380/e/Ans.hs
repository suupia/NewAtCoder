{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import qualified Data.List as List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IO
import Data.Foldable

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- IO UnionFind --}

-- UnionFind data type
data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent array
    sizeUF :: IOUArray v Int, -- Size array
    edgesUF :: IOUArray v Int, -- Edge count array
    repUF :: v -- Representative element (initial parent value)
  }

-- Create a new UnionFind structure
newUF :: (MArray a v IO, Ix v) => (v, v) -> v -> IO (UnionFind a v)
newUF (l, u) rep = do
  parent <- newArray (l, u) rep
  size <- newArray (l, u) 1
  edges <- newArray (l, u) 0
  return $ UnionFind parent size edges rep

-- Find the root of a vertex with path compression
rootUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO v
rootUF uf x = do
  let parent = parentUF uf
  p <- readArray parent x
  if p == repUF uf
    then return x
    else do
      p' <- rootUF uf p
      writeArray parent x p' -- Path compression
      return p'

-- Unite two sets
unite :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO ()
unite uf x y = do
  let parent = parentUF uf
      size = sizeUF uf
      edges = edgesUF uf

  x' <- rootUF uf x
  y' <- rootUF uf y

  when (x' == y') $ do
    edgesX <- readArray edges x'
    writeArray edges x' (edgesX + 1)

  when (x' /= y') $ do
    sizeX <- readArray size x'
    sizeY <- readArray size y'
    edgesX <- readArray edges x'
    edgesY <- readArray edges y'

    if sizeX > sizeY
      then do
        writeArray parent y' x'
        writeArray size x' (sizeX + sizeY)
        writeArray edges x' (edgesX + edgesY + 1)
      else do
        writeArray parent x' y'
        writeArray size y' (sizeX + sizeY)
        writeArray edges y' (edgesX + edgesY + 1)

-- Check if two vertices are connected
isConnectedUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO Bool
isConnectedUF uf x y = (==) <$> rootUF uf x <*> rootUF uf y

getSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getSizeUF uf x = rootUF uf x >>= readArray (sizeUF uf)

getEdgeSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getEdgeSizeUF uf@UnionFind {edgesUF} x = do
  y <- rootUF uf x
  readArray edgesUF y

{-- Main --}

-- Helper function to modify an array element
modifyArray :: (MArray a e m, Ix i) => a i e -> i -> (e -> e) -> m ()
modifyArray arr i f = readArray arr i >>= writeArray arr i . f


main :: IO ()
main = do 
  [n, q] <- getInts
  qs <- replicateM q getInts

  -- Initialize Union-Find structure for managing connectivity
  uf <- newUF @IOUArray (-1, n+2) (-1)
  -- Initialize arrays to track the left and right neighbors of each cell
  left <- newListArray @IOUArray (0, n+1) [-1..n]  -- left[i] represents the left neighbor of cell `i`
  right <- newListArray @IOUArray (0, n+1) [1..n+2] -- right[i] represents the right neighbor of cell `i`
  -- Initialize an array to track the size of each connected component
  counter <- newArray @IOUArray (0, n+1) 1 -- counter[c] tracks the number of cells with color `c`
  -- Initialize an array to track the color of the representative of each connected component
  color <- newListArray @IOUArray (0, n+1) [0..n+1] -- color[i] represents the color of the component rooted at `i`

  -- Process each query
  for_ qs $ \case
    [1, x, c] -> do
      -- Find the root of the connected component containing `x`
      root <- rootUF uf x
      -- Get the original color of the component
      originColor <- readArray color root
      -- Get the size of the component
      size <- getSizeUF uf root
      -- Update the color counters
      modifyArray counter originColor (+ negate size) -- Subtract the size from the original color count
      modifyArray counter c (+ size) -- Add the size to the new color count
      -- Check the left and right neighbors of the root
      l <- rootUF uf =<< readArray left root
      r <- rootUF uf =<< readArray right root
      -- Check the colors of the left and right neighbors
      lc <- readArray color l
      rc <- readArray color r

      -- If the left neighbor has the same color as `c`, unite them
      when (lc == c) $ unite uf l root
      -- If the right neighbor has the same color as `c`, unite them
      when (rc == c) $ unite uf root r
      -- Find the new root after possible unions
      root' <- rootUF uf root
      -- Update the color of the new root to `c`
      writeArray color root' c
      -- Update the left and right boundaries of the connected component
      l' <- readArray left l
      r' <- readArray right r
      let (newL, newR) = case (lc == c, rc == c) of
            (True, True) -> (l', r')   -- Both neighbors are connected; merge fully
            (True, False) -> (l', r)  -- Only the left neighbor is connected
            (False, True) -> (l, r')  -- Only the right neighbor is connected
            (False, False) -> (l, r)  -- Neither neighbor is connected
      -- Update the boundaries of the new root
      writeArray left root' newL
      writeArray right root' newR

    [2, c] -> do
      print =<< readArray counter c

    _ -> error "Invalid query"
      