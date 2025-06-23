{-# LANGUAGE CPP #-}
import Control.Monad
import Control.Monad.Primitive
import Control.Exception (assert)
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.ST (STUArray, newArray, runSTUArray, readArray, writeArray)
import Data.Array.Unboxed (UArray)
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Vector.Unboxed qualified as VU
import Data.HashPSQ (valid)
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

gridNeighbors :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)]
gridNeighbors grid (y, x) = filter isPassable neighbors
  where
    isPassable (ny, nx) = inRange (bounds grid) (ny, nx) && grid ! (ny, nx) == '.'
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir4]
    dir4 = [(0, 1), (0, -1), (1, 0), (-1, 0)]

directionChar :: (Int, Int) -> Char
directionChar (dy, dx) = case (dy, dx) of
  (0, 1) -> '>'
  (0, -1) -> '<'
  (1, 0) -> 'v'
  (-1, 0) -> '^'
  _ -> error "Invalid direction"

calcDirection :: (Int, Int) -> (Int, Int) -> (Int, Int)
calcDirection (y1, x1) (y2, x2) = (y2 - y1, x2 - x1)


solve :: ((Int, Int), (Int, Int)) -> UArray (Int, Int) Char -> UArray (Int, Int) Int -> (Int, Int) -> UArray (Int, Int) Char
solve b grid distGrid cur = runSTUArray $ do
  charGrid <- newArray b '.'
  subSolve charGrid [cur]
  return charGrid
  where 
    subSolve charGrid [] = return ()
    subSolve charGrid (p:curs) = do
      let neighbors = gridNeighbors grid p
          validNeighbors = [n | n <- neighbors, distGrid ! p > distGrid ! n]
          directions = [calcDirection n p | n <- validNeighbors]
          chars = map directionChar directions

      forM_ (zip validNeighbors chars) $ \((ny, nx), c) -> do
        curVal <- readArray charGrid (ny, nx)
        when (curVal == '.') $ do
          writeArray charGrid (ny, nx) c

      subSolve charGrid (validNeighbors ++ curs)

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((0, 0), (h - 1, w - 1))
  let exits = filter ((== 'E') . (grid !)) $ indices grid
  let starts = map (, 0) exits
  let dist = bfsWithBuffer (gridNeighbors grid) maxBound ((0, 0), (h - 1, w - 1)) starts
  let b = ((0,0), (h-1, w-1))
      solvedGrid = runSTUArray $ do
        charGrid <- newArray b '.'
        -- 矢印を書き込む
        forM_ (indices grid) $ \p -> do
          let c = grid ! p
          if c == '#' || c == 'E' then
            writeArray charGrid p c
          else do
            let dirs = [((y -1, x), '^'), ((y +1, x), 'v'), ((y, x -1), '<'), ((y, x +1), '>')]
                (y, x) = p
                valid = [d | ((ny, nx), d) <- dirs, inRange b (ny, nx),
                             dist ! (ny, nx) == dist ! p -1]
            case valid of
              (d:_) -> writeArray charGrid p d
              []    -> writeArray charGrid p '.'  -- 念のため（ただし guaranteed）
        return charGrid

  -- 出力
  forM_ [0.. h - 1] $ \y -> do
    forM_ [0..w - 1] $ \x -> do
      putChar (solvedGrid ! (y, x))
    putStrLn ""
