{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Control.Monad
import Control.Monad.Primitive
import Control.Exception (assert)
import Data.Array.IArray
import Data.Array.ST (STUArray, newArray, runSTUArray, readArray, writeArray)
import Data.Array.Unboxed (UArray)
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Data.Buffer --}

-- from https://github.com/cojna/iota/blob/master/src/Data/Buffer.hs
data Buffer s a = Buffer
  { bufferVars :: !(VUM.MVector s Int),
    internalBuffer :: !(VUM.MVector s a),
    internalBufferSize :: !Int
  }

_bufferFrontPos :: Int
_bufferFrontPos = 0

_bufferBackPos :: Int
_bufferBackPos = 1

-- type Queue s a = Buffer s a
newBufferAsQueue :: (VU.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsQueue n = Buffer <$> VUM.replicate 2 0 <*> VUM.unsafeNew n <*> pure n

-- type Deque s a = Buffer s a
newBufferAsDeque :: (VU.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsDeque n =
  Buffer
    <$> VUM.replicate 2 n
    <*> VUM.unsafeNew (2 * n)
    <*> pure (2 * n)

popFrontBuf :: (VU.Unbox a, PrimMonad m) => Buffer (PrimState m) a -> m (Maybe a)
popFrontBuf Buffer {bufferVars, internalBuffer} = do
  f <- VUM.unsafeRead bufferVars _bufferFrontPos
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  if f < b
    then do
      VUM.unsafeWrite bufferVars _bufferFrontPos (f + 1)
      pure <$> VUM.unsafeRead internalBuffer f
    else return Nothing
{-# INLINE popFrontBuf #-}

pushFrontBuf :: (VU.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushFrontBuf x Buffer {bufferVars, internalBuffer} = do
  f <- VUM.unsafeRead bufferVars _bufferFrontPos
  VUM.unsafeWrite bufferVars _bufferFrontPos (f - 1)
  assert (f > 0) $ do
    VUM.unsafeWrite internalBuffer (f - 1) x
{-# INLINE pushFrontBuf #-}

pushBackBuf :: (VU.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushBackBuf x Buffer {bufferVars, internalBuffer, internalBufferSize} = do
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  VUM.unsafeWrite bufferVars _bufferBackPos (b + 1)
  assert (b < internalBufferSize) $ do
    VUM.unsafeWrite internalBuffer b x
{-# INLINE pushBackBuf #-}

-- | /O(V + E)/
bfsWithBuffer :: (Ix v, VUM.Unbox v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> Array Int [(Int, Integer)] -> UArray v Int
bfsWithBuffer nextStates initial b v0s graph = runSTUArray $ do
  dist <- newArray b initial
  queue <- newBufferAsQueue (rangeSize b)

  forM_ v0s $ \(v0, d0) -> do
    writeArray dist v0 d0
    pushBackBuf v0 queue

  aux queue dist
  return dist
  where
    aux queue dist = do
      !entry <- popFrontBuf queue

      case entry of
        Nothing -> return ()
        Just v -> do
          d <- readArray dist v
          -- us <- filterM (fmap (== initial) . readArray dist) (nextStates v)
          let us = graph ! v

          forM_ us $ \ !(u, cost) -> do
            writeArray dist u $! d + cost 
            pushBackBuf u queue

          aux queue dist

gridNeighbors :: Array Int [(Int, Integer)] -> Int -> [Int]
gridNeighbors graph i = filter isPassable neighbors
  where
    isPassable i = inRange (bounds graph) i -- always true 
    neighbors = [j | (j, _) <- graph ! i]

main :: IO ()
main = do
  [n, m] <- getInts
  infos <- fmap concat $ replicateM m $ do
    [a, b, c] <- getInts
    return [(a, b, fromIntegral c:: Integer), (b, a, fromIntegral c:: Integer)]
  
  let graph = accumArray @Array (\acc a -> a : acc) ([]) (1, n) [(a, (b, c)) | (a, b, c) <- infos]
  let !_ = dbg graph

  let pairs = [(i, j) | i <- [1..n], j <- [1..n], i /= j]
  let calcMaxDistance start end = 
        let dist = bfsWithBuffer (gridNeighbors graph) 0 (1, n) [(start, 0)] graph
        in dist ! end 
  let anss = [(i, j, calcMaxDistance i j) | (i, j) <- pairs]
  let !_ = dbg anss
  let !_ = dbg n
  print n
