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
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as VUM
import Control.Monad.Primitive
import Data.Function (fix)

{-- Utilities --}

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

type Vertex = Int

-- | . と # で構成されるグリッドにおいて、ある点と隣接する . を返す関数を作る (はず……)
gridFn :: UArray (Int, Int) Char -> Vertex -> U.Vector Vertex
gridFn grid = U.map (index bnd) . U.filter p . around . unindex
  where
    w = snd (snd bnd) - snd (fst bnd) + 1
    unindex = (`divMod` w)
    bnd = bounds grid
    around yx@(!_, !_) = U.filter (inRange bnd) $ U.map (add2 yx) dir4
    p = (== '.') . (grid !)

add2 :: (Int, Int) -> (Int, Int) -> (Int, Int)
add2 (!y1, !x1) (!y2, !x2) = (y1 + y2, x1 + x2)

dir4 :: U.Vector (Int, Int)
dir4 = U.fromList [(0, 1), (0, -1), (1, 0), (-1, 0)]

-- | 幅優先探索
genericBfs :: (Vertex -> U.Vector Vertex) -> Int -> Vertex -> U.Vector Int
genericBfs gr nVerts start = U.create $ do
  let !undef = -1 :: Int

  -- 始点と各頂点間の最短距離
  !dist <- VUM.replicate nVerts undef
  VUM.unsafeWrite dist start 0

  -- キューの作成
  !queue <- newBufferAsQueue nVerts
  pushBackBuf start queue

  -- 再帰ループ
  fix $ \loop -> do
    -- キューから 1 つ要素を取り出す
    popFrontBuf queue >>= \case
      Nothing -> return () -- キューが空なら終了
      Just !v1 -> do
        !d1 <- VUM.unsafeRead dist v1
        -- v1 の隣接頂点を調べる
        U.forM_ (gr v1) $ \v2 -> do
          -- v2 が未訪問なら
          isNotVisited <- (== undef) <$> VUM.unsafeRead dist v2
          when isNotVisited $ do
            VUM.unsafeWrite dist v2 (d1 + 1)
            pushBackBuf v2 queue
        loop

  return dist

{-- Data.Buffer --}

-- https://github.com/cojna/iota/blob/master/src/Data/Buffer.hs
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
newBufferAsQueue :: (U.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsQueue n = Buffer <$> VUM.replicate 2 0 <*> VUM.unsafeNew n <*> pure n

-- type Deque s a = Buffer s a
newBufferAsDeque :: (U.Unbox a, PrimMonad m) => Int -> m (Buffer (PrimState m) a)
newBufferAsDeque n =
  Buffer
    <$> VUM.replicate 2 n
    <*> VUM.unsafeNew (2 * n)
    <*> pure (2 * n)

popFrontBuf :: (U.Unbox a, PrimMonad m) => Buffer (PrimState m) a -> m (Maybe a)
popFrontBuf Buffer {bufferVars, internalBuffer} = do
  f <- VUM.unsafeRead bufferVars _bufferFrontPos
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  if f < b
    then do
      VUM.unsafeWrite bufferVars _bufferFrontPos (f + 1)
      pure <$> VUM.unsafeRead internalBuffer f
    else return Nothing
{-# INLINE popFrontBuf #-}

pushFrontBuf :: (U.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushFrontBuf x Buffer {bufferVars, internalBuffer} = do
  f <- VUM.unsafeRead bufferVars _bufferFrontPos
  VUM.unsafeWrite bufferVars _bufferFrontPos (f - 1)
  assert (f > 0) $ do
    VUM.unsafeWrite internalBuffer (f - 1) x
{-# INLINE pushFrontBuf #-}

pushBackBuf :: (U.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushBackBuf x Buffer {bufferVars, internalBuffer, internalBufferSize} = do
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  VUM.unsafeWrite bufferVars _bufferBackPos (b + 1)
  assert (b < internalBufferSize) $ do
    VUM.unsafeWrite internalBuffer b x
{-# INLINE pushBackBuf #-}



{-- Main --}

main :: IO ()
main = do
  [r, c] <- getInts
  [sy, sx] <- getInts
  [gy, gx] <- getInts
  grid <- getCharGrid ((1, 1), (r, c)) 
  -- Calculate the shortest path from (sx, sy) to (gx, gy) in the grid
  let start = (sx, sy)
      goal = (gx, gy)
      bnd = bounds grid
      v = gridFn grid
      dist = genericBfs bnd v start
  print $ dist ! goal

