{-# LANGUAGE CPP #-}

import           Control.Exception            (assert)
import           Control.Monad
import           Control.Monad.Extra
import           Control.Monad.Primitive
import           Control.Monad.ST
import           Control.Monad.State
import qualified Data.Array.IArray            as A
import           Data.Array.IO
import           Data.Array.ST
import           Data.Array.Unboxed           (UArray)
import           Data.Bits
import           Data.Bool
import qualified Data.ByteString.Builder      as BSB
import qualified Data.ByteString.Char8        as BS
import qualified Data.ByteString.Lazy.Char8   as BSL
import           Data.Char
import           Data.Foldable
import           Data.HashMap.Strict          (HashMap)
import qualified Data.HashMap.Strict          as HashMap
import qualified Data.IntMap                  as IM
import qualified Data.IntMap.Strict           as IMS
import qualified Data.IntMap.Strict           as IntMap
import qualified Data.IntSet                  as IntSet
import qualified Data.IntSet                  as IS
import           Data.IORef
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.List.Extra
import           Data.Map.Strict              (Map)
import qualified Data.Map.Strict              as Map
import           Data.Maybe
import           Data.Ratio                   (denominator, numerator)
import           Data.Sequence                (Seq (Empty, (:<|), (:|>)), (<|),
                                               (|>))
import qualified Data.Sequence                as Seq
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Generic          as VG
import qualified Data.Vector.Unboxed          as VU
import qualified Data.Vector.Unboxed.Mutable  as VUM
import           Data.Word
import           Debug.Trace                  (traceShow)
import qualified Data.Array.Base as A

-- {{{ IO

getInt :: IO Int
getInt = head . map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

getEdges :: Int -> IO [(Int, Int)]
getEdges m = do
  fmap concat $ replicateM m $ do
    [a, b] <- getInts
    return [(a, b), (b, a)]

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

yn :: Bool -> String
yn = bool "No" "Yes"

printYn :: Bool -> IO ()
printYn = putStrLn . yn

-- }}}

-- {{{ IO Array

getArrLn :: (A.IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArrLn reader = do
  bs <- BS.getLine
  let parsed = L.unfoldr reader bs
  let n = length parsed
  return $ A.listArray (0, n - 1) parsed

getIntArrLn :: (A.IArray a Int) => IO (a Int Int)
getIntArrLn = getArrLn (BS.readInt . BS.dropWhile isSpace)

getIntegerArrLn :: (A.IArray a Integer) => IO (a Int Integer)
getIntegerArrLn = getArrLn (BS.readInteger . BS.dropWhile isSpace)

printArrInLines :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInLines = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty . A.elems

printArrInSpc :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInSpc = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty . A.elems

getVecULn :: Int -> IO (VU.Vector Int)
getVecULn n = do VU.unfoldrN n (BS.readInt . BS.dropWhile (<= ' ')) <$> BS.getLine

printVecInLines :: VU.Vector Int -> IO ()
printVecInLines = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty

printVecInSpc :: VU.Vector Int -> IO ()
printVecInSpc = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

-- 修正点: `\r` を防ぐために、許可する文字を厳密に絞る
getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) (BS.filter (\c -> c == '.' || c == '#') <$> BS.getLine)
  return (A.listArray @UArray b $ BS.unpack $ BS.concat xs)

printIntGrid :: (Show e, A.IArray a e, Ix v) => a (v, Int) e -> IO ()
printIntGrid grid = traverse_ (putStrLn . unwords . map show) $ chunksOf w (A.elems grid)
  where
    ((_, w1), (_, w2)) = A.bounds grid
    w = w2 + 1 - w1

printCharGrid :: (A.IArray a Char, Ix v) => a (v, Int) Char -> IO ()
printCharGrid grid = traverse_ putStrLn $ chunksOf w (A.elems grid)
  where
    ((_, w1), (_, w2)) = A.bounds grid
    w = w2 + 1 - w1

-- }}}

-- {{{ Grid

modifyArray :: (MArray a e m, Ix i, Monad m) => a i e -> i -> (e -> e) -> m ()
modifyArray arr idx updateFn = do
  currentValue <- readArray arr idx
  let newValue = updateFn currentValue
  writeArray arr idx newValue

rotateGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> UArray (Int, Int) e
rotateGrid grid =
  A.listArray newBnds [ grid A.! newIndex i j | i <- [rMin' .. rMax'], j <- [cMin' .. cMax'] ]
  where
    ((rMin, cMin), (rMax, cMax)) = A.bounds grid
    newBnds@((rMin', cMin'), (rMax', cMax')) = ((cMin, rMin), (cMax, rMax))
    newIndex i' j' = (rMax + rMin - j', i')

shiftGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> (Int, Int) -> UArray (Int, Int) e
shiftGrid grid (s, t) =
  A.listArray bnds [grid A.! (loop rMin rMax i s, loop cMin cMax j t) | i <- [rMin .. rMax], j <- [cMin .. cMax]]
  where
    bnds@((rMin, cMin), (rMax, cMax)) = A.bounds grid
    loop low high curr shift =
      let len = high - low + 1
          offset = curr - low
       in low + ((offset + shift) `mod` len)

prefixSumGridArray :: UArray (Int, Int) Int -> UArray (Int, Int) Int
prefixSumGridArray as = runSTUArray $ do
  s <- newArray b (0 :: Int)
  for_ (range (A.bounds as)) $ \(i, j) -> writeArray s (i + 1, j + 1) (as A.! (i, j))
  for_ [(i, j) | i <- [lh .. uh + 1], j <- [lw .. uw]] $ \(i, j) -> do
    x <- readArray s (i, j)
    Main.modifyArray s (i, j + 1) (+ x)
  for_ [(i, j) | j <- [lw .. uw + 1], i <- [lh .. uh]] $ \(i, j) -> do
    x <- readArray s (i, j)
    Main.modifyArray s (i + 1, j) (+ x)
  return s
  where
    ((lh, lw), (uh, uw)) = A.bounds as
    b = ((lh, lw), (uh + 1, uw + 1))

rectRangeSum :: UArray (Int, Int) Int -> (Int, Int) -> (Int, Int) -> Int
rectRangeSum s (a, b) (c, d) = s A.! (c, d) - s A.! (a, d) - s A.! (c, b) + s A.! (a, b)

-- }}}

-- {{{ Tuple

instance (Num a) => Num (a, a) where
  (x1, x2) + (y1, y2) = (x1 + y1, x2 + y2)
  (x1, x2) - (y1, y2) = (x1 - y1, x2 - y2)
  (x1, x2) * (y1, y2) = (x1 * y1, x2 * y2)
  negate (x1, x2) = (negate x1, negate x2)
  abs (x1, x2) = (abs x1, abs x2)
  signum (x1, x2) = (signum x1, signum x2)
  fromInteger n = (fromInteger n, fromInteger n)

--- }}}

-- {{{ List

countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

-- }}}

-- {{{ Buffer

data Buffer s a = Buffer
  { bufferVars         :: !(VUM.MVector s Int),
    internalBuffer     :: !(VUM.MVector s a),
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
  Buffer <$> VUM.replicate 2 n <*> VUM.unsafeNew (2 * n) <*> pure (2 * n)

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

-- }}}

----------------------------------------------------------------------

-- | O(V + E)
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
    isPassable (ny, nx) = inRange (A.bounds grid) (ny, nx)
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir8]
    dir8 = [(dx, dy) | dx <- [-1, 0, 1], dy <- [-1, 0, 1], (dx, dy) /= (0, 0)]

main :: IO ()
main = do
  [h, w] <- getInts
  grid <- getCharGrid ((0, 0), (h - 1, w - 1))
  let bnds = A.bounds grid

  -- T=1 に波の発生源となるマス (B1集合) を特定する
  -- (初期状態が '.' かつ、8近傍のどこかに '#' があるマス)
  let b1 = [ pos 
           | pos <- A.range bnds
           , grid A.! pos == '.'
           , any (\n -> grid A.! n == '#') (gridNeighbors grid pos)
           ]

  if null b1
    -- もし発生源がなければ、波は立ち消えてずっと '.' になる
    then do
      let ans = A.listArray @UArray bnds (repeat '.')
      printCharGrid ans
    else do
      -- B1集合を始点とした多始点BFSで最短チェビシェフ距離を求める
      let distArray = bfsWithBuffer (gridNeighbors grid) (maxBound :: Int) bnds [(pos, 0) | pos <- b1]
          
          -- T = 10^100 (偶数) の盤面判定: B1からの距離が奇数のマスが最終的に '#' となる
          ans = A.listArray @UArray bnds 
                [ if d /= maxBound && d `mod` 2 == 1 then '#' else '.' 
                | pos <- A.range bnds
                , let d = distArray A.! pos 
                ]
      printCharGrid ans
