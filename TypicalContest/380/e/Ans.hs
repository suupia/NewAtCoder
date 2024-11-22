-- {{{ Pragmas
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
-- }}}

-- {{{ Imports
import Control.Applicative
import Control.Exception
import Control.Monad
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Array.IArray
import Data.Array.IO
import Data.Array.ST
import Data.Array.Unboxed (UArray)
import Data.Bits
import Data.Bool
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.Char
import Data.Foldable
import Data.Function
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.Heap qualified as Heap
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List.Extra hiding ((!?))
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import Data.Tuple
import Data.Tuple.Extra (first3, fst3, second3, snd3, thd3, third3)
import Data.Vector qualified as V
import Data.Vector.Algorithms.Intro qualified as VAI
import Data.Vector.Generic qualified as VG
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Debug.Trace (traceShow)
-- }}}

-- {{{ IO

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = auto

getTuple3 :: IO (Int, Int, Int)
getTuple3 = auto

getWeightedEdge :: IO ((Int, Int), Int)
getWeightedEdge = do
  [u, v, w] <- getInts
  return ((u, v), w)

getIntArray :: (Int, Int) -> IO (UArray Int Int)
getIntArray b = listArray @UArray b <$> getInts

getCharArray :: (Int, Int) -> IO (UArray Int Char)
getCharArray b = listArray @UArray b <$> getLine

getStringArray :: IO (UArray Int Char)
getStringArray = do
  s <- BS.getLine
  return $ listArray @UArray (1, BS.length s) (BS.unpack s)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (listArray @UArray b $ concat xs)

printCharGrid :: (IArray a Char, Ix v) => a (v, Int) Char -> IO ()
printCharGrid grid = traverse_ putStrLn $ chunksOf w (elems grid)
  where
    ((_, w1), (_, w2)) = bounds grid
    w = w2 + 1 - w1

printIntGrid :: (Show e, IArray a e, Ix v) => a (v, Int) e -> IO ()
printIntGrid grid = traverse_ (putStrLn . unwords . map show) $ chunksOf w (elems grid)
  where
    ((_, w1), (_, w2)) = bounds grid
    w = w2 + 1 - w1

-- }}}

-- {{{ auto
-- | Read from a space-delimited `ByteString`.
class ReadBS a where
  {-# INLINE convertBS #-}
  convertBS :: BS.ByteString -> a
  default convertBS :: (Read a) => BS.ByteString -> a
  convertBS = read . BS.unpack

  -- | For use with `U.unfoldrExactN`.
  {-# INLINE readBS #-}
  readBS :: BS.ByteString -> (a, BS.ByteString)
  readBS !bs =
    let (!bs1, !bs2) = BS.break isSpace bs
     in (convertBS bs1, bs2)

  -- | For use with `U.unfoldr`.
  {-# INLINE readMayBS #-}
  readMayBS :: BS.ByteString -> Maybe (a, BS.ByteString)
  readMayBS !bs
    | BS.null bs = Nothing
    | otherwise =
        let (!bs1, !bs2) = BS.break isSpace bs
         in Just (convertBS bs1, bs2)

instance ReadBS Int where
  {-# INLINE convertBS #-}
  convertBS = fst . readBS
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS = BS.readInt

instance ReadBS Integer where
  {-# INLINE convertBS #-}
  convertBS = fst . readBS
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS = BS.readInteger

instance ReadBS Float

instance ReadBS Double

instance ReadBS Char where
  {-# INLINE convertBS #-}
  convertBS = BS.head

instance ReadBS String where
  {-# INLINE convertBS #-}
  convertBS = BS.unpack

instance ReadBS BS.ByteString where
  {-# INLINE convertBS #-}
  convertBS = id

instance (ReadBS a1, ReadBS a2) => ReadBS (a1, a2) where
  {-# INLINE convertBS #-}
  convertBS !bs0 =
    let (!a1, !bs1) = readBS (BS.dropWhile isSpace bs0)
        !a2 = convertBS (BS.dropWhile isSpace bs1)
     in (a1, a2)
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS !bs0 = do
    (!x1, !bs1) <- readMayBS bs0
    (!x2, !bs2) <- readMayBS bs1
    Just ((x1, x2), bs2)

instance (ReadBS a1, ReadBS a2, ReadBS a3) => ReadBS (a1, a2, a3) where
  {-# INLINE convertBS #-}
  convertBS !bs0 =
    let (!a1, !bs1) = readBS (BS.dropWhile isSpace bs0)
        (!a2, !bs2) = readBS (BS.dropWhile isSpace bs1)
        !a3 = convertBS (BS.dropWhile isSpace bs2)
     in (a1, a2, a3)
  {-# INLINE readBS #-}
  readBS = fromJust . readMayBS
  {-# INLINE readMayBS #-}
  readMayBS !bs0 = do
    (!x1, !bs1) <- readMayBS bs0
    (!x2, !bs2) <- readMayBS bs1
    (!x3, !bs3) <- readMayBS bs2
    Just ((x1, x2, x3), bs3)

-- | Parses one line via the `ReadBS` class.
auto :: (ReadBS a) => IO a
auto = convertBS <$> BS.getLine

-- }}}

-- {{{ Debugging
#ifndef ATCODER
dbg :: Show a => a -> ()
dbg !x = let !_ = traceShow x () in ()

#else
dbg :: (Show a) => a -> ()
dbg = const ()

#endif
-- }}}

{-- IO UnionFind --}

data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent vertex / -1 for representative
    sizeUF :: IOUArray v Int, -- Size of the set (search by representative)
    edgesUF :: IOUArray v Int -- Number of edges
  }

-- Create a new UnionFind structure
newUF :: (MArray a v IO, Ix v) => (v, v) -> v -> IO (UnionFind a v)
newUF (l, u) rep =
  UnionFind
    <$> newArray (l, u) rep
    <*> newArray (l, u) 1
    <*> newArray (l, u) 0

-- Find the root of a vertex with path compression
rootUF :: (MArray a v m, Ix v) => UnionFind a v -> v -> m v
rootUF uf x = do
  parent <- readArray (parentUF uf) x
  if parent == x
    then return x
    else do
      root <- rootUF uf parent
      writeArray (parentUF uf) x root
      return root

-- Unite two sets
unite :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO ()
unite uf x y = do
  let parentArr = parentUF uf
  let sizeArr = sizeUF uf
  let edgesArr = edgesUF uf

  rootX <- rootUF uf x
  rootY <- rootUF uf y

  if rootX == rootY
    then do
      edges <- readArray edgesArr rootX
      writeArray edgesArr rootX (edges + 1)
    else do
      sizeX <- readArray sizeArr rootX
      sizeY <- readArray sizeArr rootY
      edgesX <- readArray edgesArr rootX
      edgesY <- readArray edgesArr rootY

      if sizeX > sizeY
        then do
          writeArray parentArr rootY rootX
          writeArray sizeArr rootX (sizeX + sizeY)
          writeArray edgesArr rootX (edgesX + edgesY + 1)
        else do
          writeArray parentArr rootX rootY
          writeArray sizeArr rootY (sizeX + sizeY)
          writeArray edgesArr rootY (edgesX + edgesY + 1)


{-- Main --}

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getInts

  uf <- newUF @IOUArray (0, n + 1) 0 -- UnionFind bounds are now (0, n + 1)
  left <- newListArray @IOUArray (0, n + 1) [0 .. n] -- Representative -> Left vertex index
  right <- newListArray @IOUArray (0, n + 1) [1 .. n + 1] -- Representative -> Right vertex index
  counter <- newArray @IOUArray (0, n + 1) 1 -- Color -> Number of cells of that color
  color <- newListArray @IOUArray (0, n + 1) [0 .. n + 1] -- Representative -> Color

  for_ qs $ \query -> case query of
    [1, x, c] -> do
      -- Find the root of the vertex
      v <- rootUF uf x

      -- Update color counters
      originColor <- readArray color v
      size <- readArray (sizeUF uf) v
      modifyArray counter originColor (subtract size)
      modifyArray counter c (+ size)

      -- Update left and right bounds
      l <- rootUF uf =<< readArray left v
      r <- rootUF uf =<< readArray right v

      lc <- readArray color l
      rc <- readArray color r

      -- Unite components if colors match
      when (lc == c) $ unite uf l v
      when (rc == c) $ unite uf v r

      -- Update color of the new representative
      v' <- rootUF uf v
      writeArray color v' c

      -- Update the bounds of the connected component
      l' <- readArray left l
      r' <- readArray right r
      let (newL, newR) = case (lc == c, rc == c) of
            (True, True) -> (l', r')
            (True, False) -> (l', r)
            (False, True) -> (l, r')
            (False, False) -> (l, r)
      writeArray left v' newL
      writeArray right v' newR

    [2, c] -> do
      -- Print the number of cells of color `c`
      print =<< readArray counter c

    _ -> error "Invalid"

-- Utility function for modifying an array
modifyArray :: (MArray a e IO, Ix i) => a i e -> i -> (e -> e) -> IO ()
modifyArray arr idx f = do
  val <- readArray arr idx
  writeArray arr idx (f val)
