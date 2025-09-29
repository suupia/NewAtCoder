{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Control.Monad
import Control.Monad.Primitive
import Control.Monad.ST (ST)
import Control.Exception (assert)
import Data.Array.IArray
import Data.Array.ST (STUArray, newArray, runSTUArray, readArray, writeArray)
import Data.Array.Unboxed (UArray)
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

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

newBufferAsQueue :: (VU.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsQueue n = Buffer <$> VUM.replicate 2 0 <*> VUM.unsafeNew n <*> pure n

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

-- 変更点①: nextStates が dist も受け取る
-- | /O(V + E)/
bfsWithBuffer
  :: (Ix v, VUM.Unbox v)
  => (STUArray s v Int -> v -> ST s [v]) -- ^ nextStates (monadic)
  -> Int                                  -- ^ initial
  -> (v, v)                               -- ^ bounds
  -> [(v, Int)]                           -- ^ 初期頂点
  -> UArray v Int
bfsWithBuffer nextStates initial b v0s = runSTUArray $ do
  dist  <- newArray b initial                         -- :: STUArray s v Int
  queue <- (newBufferAsQueue (rangeSize b))           -- 型注釈で ST を固定
             :: ST s (Buffer s v)

  forM_ v0s $ \(v0, d0) -> do
    writeArray dist v0 d0
    pushBackBuf v0 queue

  let go :: ST s ()
      go = do
        me <- popFrontBuf queue
        case me of
          Nothing -> pure ()
          Just v  -> do
            d  <- readArray dist v
            ns <- nextStates dist v                     -- ← ST 内で近傍生成
            forM_ ns $ \u -> do
              du <- readArray dist u
              when (du == initial) $ do
                writeArray dist u (d + 1)
                pushBackBuf u queue
            go
  go
  pure dist

dir4 :: [(Int,Int)]
dir4 = [(0,1),(0,-1),(1,0),(-1,0)]

neighbors :: Int -> Int -> [(Int,Int)]
neighbors x y = [(y+dy, x+dx) | (dy,dx) <- dir4]

printCharGrid :: UArray (Int, Int) Char -> IO ()
printCharGrid grid = do
  let ((sy, sx), (ey, ex)) = bounds grid
  forM_ [sy .. ey] $ \y -> do
    putStrLn [grid ! (y, x) | x <- [sx .. ex]]

-- 変更点③: 距離配列を受け取り、dist ≤ d の近傍がちょうど 1 つなら次へ
gridNeighborsM
  :: UArray (Int, Int) Char
  -> STUArray s (Int, Int) Int
  -> (Int, Int)
  -> ST s [(Int, Int)]
gridNeighborsM grid dist (y, x) = do
  let ((sy,sx),(ey,ex)) = bounds grid
      inR p = inRange ((sy,sx),(ey,ex)) p
      nsXY x0 y0 = [(y0+dy, x0+dx) | (dy,dx) <- dir4]
  d <- readArray dist (y, x)

  -- 候補 u は「まだ白」「グリッド上」「文字は '.'」
  let candUs =
        [ u
        | u@(uy,ux) <- nsXY x y
        , inR u
        , grid ! u == '.'
        ]
  -- 未訪問かつ「u の近傍のうち dist ≤ d がちょうど1」だけ残す
  flip filterM candUs $ \u@(uy,ux) -> do
    du <- readArray dist u
    if du /= maxBound
      then pure False
      else do
        cnt <- fmap sum $ forM (nsXY ux uy) $ \q -> do
          if inR q
            then do
              dv <- readArray dist q
              pure $ if dv <= d then 1 else 0
            else pure 0
        pure (cnt == 1)

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))

  let seeds = [ ((y,x), 0) | y <- [1..h], x <- [1..w], grid ! (y,x) == '#' ]
  if null seeds
    then print (0 :: Int)
    else do
      let distArray = bfsWithBuffer (gridNeighborsM grid) maxBound ((1,1),(h,w)) seeds
          dbgDisArray = listArray (bounds distArray)
                         [ if v == maxBound then '.' else '#'
                         | v <- elems distArray ] :: UArray (Int,Int) Char
          emptyCount = length . filter (== maxBound) . elems $ distArray
          ans = h * w - emptyCount
      print ans
      printCharGrid dbgDisArray
