{-# LANGUAGE CPP #-}
import Control.Monad
import Data.Array.IArray
import Data.Array.IO
import Data.Array.Unboxed (UArray)
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List.Extra hiding ((!?))
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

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


{-- Main --}

-- Main solution
solve :: Int -> Int -> [(Int, Int, Int)] -> IO [String]
solve n q queries = do
  -- Initialize UnionFind
  uf <- newUF @IOUArray (0, n - 1) (-1 :: Int)
  results <- forM queries $ \(p, a, b) ->
    if p == 0
      then do
        unite uf a b
        return Nothing
      else do
        connected <- isConnectedUF uf a b
        return $ Just (if connected then "Yes" else "No")
  return $ catMaybes results

-- Input and output handling
main :: IO ()
main = do
  [n, q] <- getInts
  queries <- replicateM q $ do
    [p, a, b] <- getInts
    return (p, a, b)
  results <- solve n q queries
  mapM_ putStrLn results