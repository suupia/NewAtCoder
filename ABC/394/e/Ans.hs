{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import Control.Monad
import Control.Monad.ST
import Control.Monad.Primitive
import Control.Exception (assert)
import Data.Array.IArray
import Data.Array.ST (STUArray, newArray, runSTUArray, readArray, writeArray) 
import Data.Array.Unboxed (UArray)
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

-- **双方向BFSを用いた最短回文パス探索**
bfsWithBuffer :: Int -> UArray (Int, Int) Char -> UArray (Int, Int) Int
bfsWithBuffer n infos = runSTUArray $ do
  let inf = maxBound :: Int
  dist <- newArray ((1, 1), (n, n)) inf :: ST s (STUArray s (Int, Int) Int)
  queue <- newBufferAsQueue (n * n)

  -- 初期化：自身に対する回文パスは長さ 0
  forM_ [1..n] $ \i -> do
    writeArray dist (i, i) 0
    pushBackBuf (i, i, 0) queue

  aux queue dist
  return dist
  where
    aux queue dist = do
      entry <- popFrontBuf queue
      case entry of
        Nothing -> return ()
        Just (a, b, d) -> do
          let candidates = [(x, y) | x <- [1..n], y <- [1..n], infos ! (a, x) == infos ! (b, y), infos ! (a, x) /= '-']
          forM_ candidates $ \(x, y) -> do
            currentDist <- readArray dist (x, y)
            when (currentDist == maxBound) $ do
              writeArray dist (x, y) (d + 2)
              pushBackBuf (x, y, d + 2) queue

-- **Bufferによる高速キュー**
data Buffer s a = Buffer
  { bufferVars :: !(VUM.MVector s Int),
    internalBuffer :: !(VUM.MVector s a),
    internalBufferSize :: !Int
  }

_bufferFrontPos, _bufferBackPos :: Int
_bufferFrontPos = 0
_bufferBackPos = 1

newBufferAsQueue :: (VU.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsQueue n = Buffer <$> VUM.replicate 2 0 <*> VUM.unsafeNew n <*> pure n

popFrontBuf :: (VU.Unbox a, PrimMonad m) => Buffer (PrimState m) a -> m (Maybe a)
popFrontBuf Buffer {bufferVars, internalBuffer} = do
  f <- VUM.unsafeRead bufferVars _bufferFrontPos
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  if f < b
    then do
      VUM.unsafeWrite bufferVars _bufferFrontPos (f + 1)
      pure <$> VUM.unsafeRead internalBuffer f
    else return Nothing

pushBackBuf :: (VU.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushBackBuf x Buffer {bufferVars, internalBuffer, internalBufferSize} = do
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  VUM.unsafeWrite bufferVars _bufferBackPos (b + 1)
  VUM.unsafeWrite internalBuffer b x

-- **メイン関数**
main :: IO ()
main = do
  n <- getInt
  infos <- getCharGrid ((1, 1), (n, n))
  let result = bfsWithBuffer n infos

  -- 出力処理
  forM_ [1..n] $ \i -> do
    putStrLn . unwords $ [if result ! (i, j) == maxBound then "-1" else show (result ! (i, j)) | j <- [1..n]]
