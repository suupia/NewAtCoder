{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Control.Monad
import Control.Monad.Primitive
import Control.Exception (assert)
import Data.Array.IArray
import Data.Array.ST (STUArray, newArray, runSTUArray, readArray, writeArray)
import Data.Array.Unboxed (UArray)
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU
import Control.Monad.ST (runST)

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

{-- Data.Buffer (既存) --}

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

pushBackBuf :: (VU.Unbox a, PrimMonad m) => a -> Buffer (PrimState m) a -> m ()
pushBackBuf x Buffer {bufferVars, internalBuffer, internalBufferSize} = do
  b <- VUM.unsafeRead bufferVars _bufferBackPos
  VUM.unsafeWrite bufferVars _bufferBackPos (b + 1)
  assert (b < internalBufferSize) $ do
    VUM.unsafeWrite internalBuffer b x
{-# INLINE pushBackBuf #-}

-- 4近傍
dir4 :: [(Int,Int)]
dir4 = [(0,1),(0,-1),(1,0),(-1,0)]

neighbors4 :: ((Int,Int),(Int,Int)) -> (Int,Int) -> [(Int,Int)]
neighbors4 b (y,x) =
  [ (ny,nx)
  | (dy,dx) <- dir4
  , let ny = y + dy
  , let nx = x + dx
  , inRange b (ny,nx)
  ]

#ifndef ATCODER
printCharGrid :: UArray (Int, Int) Char -> IO ()
printCharGrid grid = do
  let ((sy, sx), (ey, ex)) = bounds grid
  forM_ [sy .. ey] $ \y -> do
    putStrLn [grid ! (y, x) | x <- [sx .. ex]]
#endif

-- ここから実際の解法（ラウンド同時更新）
solve :: UArray (Int,Int) Char -> Int
solve grid = runST $ do
  let bnds = bounds grid
      cells = range bnds
      n = rangeSize bnds

  black <- newArray bnds False :: ST s (STUArray s (Int,Int) Bool)
  cnt   <- newArray bnds 0     :: ST s (STUArray s (Int,Int) Int)

  -- 初期黒をセット
  forM_ cells $ \p -> when (grid ! p == '#') $ writeArray black p True

  -- 初期の白マスについて黒隣接数を数える
  forM_ cells $ \p@(y,x) -> do
    b <- readArray black p
    when (not b) $ do
      s <- foldM
             (\acc q -> do bq <- readArray black q
                           pure $! acc + (if bq then 1 else 0))
             0
             (neighbors4 bnds (y,x))
      writeArray cnt p s

  -- キュー2本（現在ラウンド / 次ラウンド候補）
  qCur <- newBufferAsQueue n
  qNxt <- newBufferAsQueue n

  -- 初期キュー: cnt==1 の白マス
  forM_ cells $ \p -> do
    b <- readArray black p
    when (not b) $ do
      c <- readArray cnt p
      when (c == 1) $ pushBackBuf p qCur

  let processOne p = do
        bp <- readArray black p
        when (not bp) $ do
          -- 今ラウンドで黒化
          writeArray black p True
          -- 隣接白の cnt を増やし、次ラウンド候補に積む（重複OK）
          forM_ (neighbors4 bnds p) $ \q -> do
            bq <- readArray black q
            when (not bq) $ do
              v <- readArray cnt q
              writeArray cnt q (v+1)
              pushBackBuf q qNxt

      -- 現ラウンドを全部処理、何か処理したか返す
      drainCur had = do
        mp <- popFrontBuf qCur
        case mp of
          Nothing -> pure had
          Just p  -> processOne p >> drainCur True

      -- 次ラウンドのキューを組み立て（cnt==1 の白のみ残す）
      buildNext = do
        mp <- popFrontBuf qNxt
        case mp of
          Nothing -> pure ()
          Just q  -> do
            bq <- readArray black q
            if bq
              then buildNext
              else do
                v <- readArray cnt q
                when (v == 1) $ pushBackBuf q qCur
                buildNext

      loop = do
        did <- drainCur False
        if not did
          then do
            -- 終了: 黒の総数を数える
            foldM (\acc p -> do b <- readArray black p
                                pure $! acc + (if b then 1 else 0))
                  0
                  cells
          else buildNext >> loop

  loop

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((1,1),(h,w))
  print (solve grid)
