module Lib.UnionFind where

import           Data.Array.IO
import           Data.IORef
import           Data.Ix       (Ix, rangeSize)

{-- IO UnionFind --}

-- UnionFind data type
data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent array
    sizeUF   :: IOUArray v Int, -- Size array
    edgesUF  :: IOUArray v Int, -- Edge count array
    countUF  :: IORef Int, -- 連結成分数 (追加)
    repUF    :: v -- Representative element
  }

-- Create a new UnionFind structure
newUF :: (MArray a v IO, Ix v) => (v, v) -> v -> IO (UnionFind a v)
newUF (l, u) rep = do
  parent <- newArray (l, u) rep
  size <- newArray (l, u) 1
  edges <- newArray (l, u) 0
  -- 初期状態の連結成分数は要素数と一致
  count <- newIORef (rangeSize (l, u))
  return $ UnionFind parent size edges count rep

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
      count = countUF uf

  x' <- rootUF uf x
  y' <- rootUF uf y

  if x' == y'
    then do
      edgesX <- readArray edges x'
      writeArray edges x' (edgesX + 1)
    else do
      -- 異なる親が統合されるので、連結成分数を1減らす
      modifyIORef' count (subtract 1)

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

-- 連結成分数を取得 O(1)
getCountUF :: UnionFind a v -> IO Int
getCountUF uf = readIORef (countUF uf)

-- (以下、既存の関数はそのまま)
isConnectedUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO Bool
isConnectedUF uf x y = (==) <$> rootUF uf x <*> rootUF uf y

getSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getSizeUF uf@UnionFind {sizeUF} x = do
  y <- rootUF uf x
  readArray sizeUF y
