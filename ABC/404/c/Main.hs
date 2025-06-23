{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array.IO
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)
import qualified Data.IntMap  as IM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- IO UnionFind --}

-- UnionFind data type
data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent array
    sizeUF   :: IOUArray v Int, -- Size array
    edgesUF  :: IOUArray v Int, -- Edge count array
    repUF    :: v -- Representative element (initial parent value)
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
getSizeUF uf@UnionFind {sizeUF} x = do
  y <- rootUF uf x
  readArray sizeUF y

getEdgeSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getEdgeSizeUF uf@UnionFind {edgesUF} x = do
  y <- rootUF uf x
  readArray edgesUF y

getParentsUF :: (IArray ia v, MArray a v m, Ix v) => UnionFind a v -> m (ia v v)
getParentsUF UnionFind {parentUF} = freeze parentUF

getSizesUF :: (MArray a v IO, Ix v) => UnionFind a v -> IO (UArray v Int)
getSizesUF UnionFind {sizeUF} = freeze sizeUF

getEdgeSizesUF :: (MArray a v IO, Ix v) => UnionFind a v -> IO (UArray v Int)
getEdgeSizesUF UnionFind {edgesUF} = freeze edgesUF

solve n uvs = do
  -- Initialize UnionFind
  uf <- newUF (1, n) (-1 :: Int) :: IO (UnionFind IOUArray Int)
  forM_ uvs $ \(u, v) -> do
    unite uf u v
  parents <- getParentsUF uf :: IO (UArray Int Int)
  let groupCount = length $ filter (\parent -> parent == -1) $ elems parents
  let !_ = dbg ("Group Count: " ++ show groupCount)
  let counter1 = IM.fromList [(u, 1 :: Int) | (u, v) <- uvs] 
  let !_ = dbg ("Counter1: " ++ show counter1)
  let counter2 = IM.fromList [(v, 1 :: Int) | (u, v) <- uvs]
  let !_ = dbg ("Counter2: " ++ show counter2)
  let counter = IM.unionWith (+) counter1 counter2
  let !_ = dbg ("Counter: " ++ show counter)
  let counterList = IM.toList counter
  let !_ = dbg ("Counter List: " ++ show counterList)
  let allPath = all (\(u, v) -> v == 2) counterList 
  let !_ = dbg ("All Path: " ++ show allPath)
  let apperCount = accumArray (+) 0 (1, n) (map (,1) (map fst uvs ++ map snd uvs))  :: UArray Int Int
  let !_ = dbg ("Apper Count: " ++ show apperCount)
  let allPath = all (== 2) (elems apperCount)
  let ans = if (groupCount == 1 && allPath)
            then "Yes" 
            else "No"
  return ans

main :: IO ()
main = do
  [n, m] <- getInts
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u, v)
  ans <- solve n uvs
  putStrLn ans
