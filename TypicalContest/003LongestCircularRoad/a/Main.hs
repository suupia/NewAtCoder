{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Control.Monad.Primitive
import Control.Exception (assert)
import Data.Array.IArray

import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU
import Data.Array.Unboxed
import Data.Array.ST
import Data.Function (on)
import Data.Tuple (swap)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}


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
bfsWithBuffer :: (Ix v, VUM.Unbox v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfsWithBuffer nextStates initial b v0s = runSTUArray $ do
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
          us <- filterM (fmap (== initial) . readArray dist) (nextStates v)

          forM_ us $ \ !u -> do
            writeArray dist u $! d + 1
            pushBackBuf u queue

          aux queue dist


main :: IO ()
main = do
  n <- readLn :: IO Int
  infos <- replicateM (n - 1) $ do
    [a, b] <- map read . words <$> getLine
    return (a, b)
  let adjList = accumArray (flip (:)) [] (1, n) (infos ++ map swap infos) :: Array Int [Int]
      edges v = adjList ! v
  let distFrom1 = bfsWithBuffer edges (-1) (1, n) [(1, 0)]
      v = fst $ maximumBy (compare `on` snd) $ assocs distFrom1
  let distFromV = bfsWithBuffer edges (-1) (1, n) [(v, 0)]
      diameter = maximum $ elems distFromV
  print (diameter + 1)
