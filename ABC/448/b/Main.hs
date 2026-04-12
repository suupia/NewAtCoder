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

-- {{{ IO

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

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

-- | Array要素を改行区切りで出力
printArrInLines :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInLines = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty . A.elems

-- | Array要素を空白区切りで出力
printArrInSpc :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInSpc = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty . A.elems

getVecULn :: Int -> IO (VU.Vector Int)
getVecULn n = do VU.unfoldrN n (BS.readInt . BS.dropWhile (<= ' ')) <$> BS.getLine

-- | Vector要素を改行区切りで出力
printVecInLines :: VU.Vector Int -> IO ()
printVecInLines = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty

-- | Vector要素を空白区切りで出力
printVecInSpc :: VU.Vector Int -> IO ()
printVecInSpc = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) (BS.filter (/= ' ') <$> BS.getLine)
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

-- |
-- GHC 9.4.5 環境向けに自作した配列要素更新関数。
-- modifyArray の代わりに使用する。
modifyArray ::
  (MArray a e m, Ix i, Monad m) =>
  -- | 可変配列
  a i e ->
  -- | インデックス
  i ->
  -- | 値を更新する関数
  (e -> e) ->
  -- | 戻り値（副作用）
  m ()
modifyArray arr idx updateFn = do
  -- 1. 現在の要素の値を読み込む (readArray)
  currentValue <- readArray arr idx

  -- 2. 更新関数を適用して新しい値を計算
  let newValue = updateFn currentValue

  -- 3. 新しい値を配列に書き込む (writeArray)
  writeArray arr idx newValue

-- 反時計回り に90度回転
rotateGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> UArray (Int, Int) e
rotateGrid grid =
  A.listArray
    newBnds
    [ grid A.! newIndex i j
      | i <- [rMin' .. rMax'],
        j <- [cMin' .. cMax']
    ]
  where
    -- 元の配列の境界
    ((rMin, cMin), (rMax, cMax)) = A.bounds grid

    -- 回転後の新しい配列の境界
    -- (r, c) -> (c, r) になるため、rとcの範囲が入れ替わる
    newBnds@((rMin', cMin'), (rMax', cMax')) = ((cMin, rMin), (cMax, rMax))

    -- (i', j') は回転後の座標
    -- (i, j) は元の座標
    -- 元の座標 (i, j) = newIndex (i', j')
    -- 反時計回り (CCW): (i', j') の要素は、元の配列の (rMax - j' + rMin, i') の値
    newIndex :: Int -> Int -> (Int, Int)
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

-- グリッドの配列から二次元累積和を構築する (速度を稼ぐため MArray を利用)
-- ((1,1), (h, w)) -> ((1, 1), (h + 1, w + 1)) になる (+1 は scanl の 0 が追加される)
prefixSumGridArray :: UArray (Int, Int) Int -> UArray (Int, Int) Int
prefixSumGridArray as = runSTUArray $ do
  s <- newArray b (0 :: Int)

  -- 元の値を s の対応する (i+1, j+1) にコピー
  for_ (range (A.bounds as)) $ \(i, j) -> do
    writeArray s (i + 1, j + 1) (as A.! (i, j))

  -- 行方向の累積和 (i=lh..uh+1, j=lw..uw)
  for_ [(i, j) | i <- [lh .. uh + 1], j <- [lw .. uw]] $ \(i, j) -> do
    x <- readArray s (i, j)
    Main.modifyArray s (i, j + 1) (+ x)

  -- 列方向の累積和 (j=lw..uw+1, i=lh..uh)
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

-- | Count the number of elements satisfying a predicate
countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

-- }}}

-- {{{ Binary Search

-- | 左が false / 右が true で境界を引く
bisect :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect (ng, ok) f
  | abs (ok - ng) == 1 = (ng, ok)
  | f m = bisect (ng, m) f
  | otherwise = bisect (m, ok) f
  where
    m = (ok + ng) `div` 2

-- | 左が true / 右が false で境界を引く
bisect2 :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect2 (ok, ng) f
  | abs (ng - ok) == 1 = (ok, ng)
  | f m = bisect2 (m, ng) f
  | otherwise = bisect2 (ok, m) f
  where
    m = (ok + ng) `div` 2

-- | 左が false / 右が true で境界を引く
bisectM :: (Monad m, Integral a) => (a, a) -> (a -> m Bool) -> m (a, a)
bisectM (ng, ok) f
  | abs (ok - ng) == 1 = return (ng, ok)
  | otherwise = do
      x <- f mid
      if x
        then bisectM (ng, mid) f
        else bisectM (mid, ok) f
  where
    mid = (ok + ng) `div` 2

lookupGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGE x xs = do
  idx <- boundGE x xs
  return (xs A.! idx)

lookupGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGT x xs = do
  idx <- boundGT x xs
  return (xs A.! idx)

lookupLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLT x xs = do
  idx <- boundLT x xs
  return (xs A.! idx)

lookupLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLE x xs = do
  idx <- boundLE x xs
  return (xs A.! idx)

boundGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGE x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ok > ub then Nothing else Just ok

boundGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGT x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ok > ub then Nothing else Just ok

boundLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLT x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ng < lb then Nothing else Just ng

boundLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLE x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ng < lb then Nothing else Just ng

-- }}}

-- {{{ Shakutori

-- | Code borrowed from 4tsuzuru on Zenn: "Haskellでしゃくとり法を攻略する"
-- | https://zenn.dev/osushi0x/articles/e5bd9fe60abee4
shakutori ::
  (a -> b -> Bool) -> -- 条件 p
  (b -> a -> b) -> -- 右端を伸ばす演算 op
  (b -> a -> b) -> -- 左端を縮める演算 invOp
  b -> -- 初期値 identity
  [a] -> -- 入力リスト as
  [Int] -- 条件を満たす部分列の長さのリスト
shakutori p op invOp identity as = go as as 0 identity
  where
    -- 右端が空になったら、左端を1つ縮める
    go lls@(l : ls) [] len res = len : go ls [] (len - 1) (invOp res l)
    go lls@(l : ls) rrs@(r : rs) len res
      -- 条件 p を満たすなら、右端を1つ伸ばす
      | p r res = go lls rs (len + 1) (op res r)
      -- 長さが0であれば、スキップする
      | len == 0 = 0 : go ls rs 0 identity
      -- 条件 p を満たさないなら、左端を1つ縮める
      | otherwise = len : go ls rrs (len - 1) (invOp res l)
    go _ _ _ _ = []

-- }}}

-- {{{ BFS

-- | Breadth First Search
-- | O(V + E)
bfs :: (Ix v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfs nextVs initDist b v0s = runSTUArray $ do
  dist <- newArray b initDist
  -- Set the initial distances
  forM_ v0s $ uncurry (writeArray dist)
  -- Manage the queue as a list
  let initialQueue = [v0 | (v0, _) <- v0s]
  aux initialQueue dist
  return dist
  where
    aux [] _ = return () -- Exit if the queue is empty
    aux (v : queue) dist = do
      d <- readArray dist v
      -- Enumerate unvisited vertices
      us <- filterM (fmap (== initDist) . readArray dist) (nextVs v)
      -- Set the distances of the unvisited vertices
      forM_ us $ \u -> do
        writeArray dist u (d + 1)
      aux (queue ++ us) dist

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

--- }}}

-- {{{ UnionFind

{-- IO UnionFind --}

-- UnionFind data type
data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent array
    sizeUF   :: IOUArray v Int, -- Size array
    edgesUF  :: IOUArray v Int, -- Edge count array
    countUF  :: IORef Int, -- 連結成分数 (追加)
    repUF    :: v -- Representative element
  }

-- Create a new UnionFind structure
newUF :: (MArray a v IO, Ix v) => (v, v) -> v -> IO (UnionFind a v)
newUF (l, u) rep = do
  parent <- newArray (l, u) rep
  size <- newArray (l, u) 1
  edges <- newArray (l, u) 0
  -- 初期状態の連結成分数は要素数と一致
  count <- newIORef (rangeSize (l, u))
  return $ UnionFind parent size edges count rep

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
      count = countUF uf

  x' <- rootUF uf x
  y' <- rootUF uf y

  if x' == y'
    then do
      edgesX <- readArray edges x'
      writeArray edges x' (edgesX + 1)
    else do
      -- 異なる親が統合されるので、連結成分数を1減らす
      modifyIORef' count (subtract 1)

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

-- 連結成分数を取得 O(1)
getCountUF :: UnionFind a v -> IO Int
getCountUF uf = readIORef (countUF uf)

-- (以下、既存の関数はそのまま)
isConnectedUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO Bool
isConnectedUF uf x y = (==) <$> rootUF uf x <*> rootUF uf y

getSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getSizeUF uf@UnionFind {sizeUF} x = do
  y <- rootUF uf x
  readArray sizeUF y

-- }}}

-- {{{ DP

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( A.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumDP f combine initial (l, u) v0s xs =
  let dp = A.accumArray combine initial (l, u) v0s
   in foldl' transition dp xs
  where
    transition dp x =
      A.accum combine dp $
        concatMap (filter (inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

-- 畳み込みDP
-- 時間的遷移時に、状態空間は前の状態を引き継がず都度リセットされる (accumArray)
-- ex) accumArrayDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumArrayDP ::
  ( A.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumArrayDP f combine initial (l, u) v0s xs =
  let dp = A.accumArray combine initial (l, u) v0s
   in foldl' transition dp xs
  where
    transition dp x =
      A.accumArray combine initial (l, u) $
        concatMap (filter (inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

-- }}}

-- {{{ Number

-- 上限 m までの素数をリストで返す
primes :: Int -> [Int]
primes m = 2 : [i * 2 + 1 | (i, True) <- A.assocs $ sieveUA m]

-- 内部的なふるい関数（奇数のみを扱う最適化済み）
sieveUA :: Int -> UArray Int Bool
sieveUA top = runSTUArray $ do
  let m = (top - 1) `div` 2
      r = floor . sqrt $ fromIntegral top + 1

  -- 全てTrue（素数候補）で初期化
  sieve <- newArray (1, m) True

  -- ふるい落とし処理
  forM_ [1 .. r `div` 2] $ \i -> do
    isPrime <- readArray sieve i
    when isPrime $ do
      -- 2*i*(i+1) は (2i+1)^2 に対応するインデックス
      -- 2*i+1 は (2i+1)*2 に対応するステップ（奇数倍のみ）
      forM_ [2 * i * (i + 1), 2 * i * (i + 2) + 1 .. m] $ \j -> do
        writeArray sieve j False
  return sieve

-- | Convert a number into its digits in a given base (most significant digit first)
digitsInBase :: Int -> Int -> [Int]
digitsInBase _ 0 = [0]
digitsInBase base n = go n []
  where
    b = base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (r : acc)

-- | Convert a list of digits in a given base (most significant digit first) into a number
fromDigitsInBase :: (Foldable t, Num a) => a -> t a -> a
fromDigitsInBase base = foldl' (\acc i -> acc * base + i) 0

-- }}}

-- {{{ Buffer
--
{-- Data.Buffer --}

-- from https://github.com/cojna/iota/blob/master/src/Data/Buffer.hs
data Buffer s a = Buffer
  { bufferVars         :: !(VUM.MVector s Int),
    internalBuffer     :: !(VUM.MVector s a),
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

-- }}}

-- {{{ Fenwink Tree

{-- Fenwick Tree --}

data FenwickTree s = FenwickTree
  { size :: Int,
    tree :: VUM.MVector s Int
  }

-- | Fenwick Tree を初期化する。
-- | O(n)
newFenwickTree :: Int -> ST s (FenwickTree s)
newFenwickTree n = FenwickTree n <$> VUM.replicate (n + 1) 0

-- | idx 番目の要素に val を加える。
-- | 0-indexed で受け取り、内部で 1-indexed に変換して処理。
-- | O(log n)
addFT :: FenwickTree s -> Int -> Int -> ST s ()
addFT (FenwickTree n v) idx val = go (idx + 1)
  where
    go i
      | i > n = return ()
      | otherwise = VUM.modify v (+ val) i >> go (i + (i .&. (-i)))

-- | 半開区間 [l, r) の和を取得する。
-- | O(log n)
sumFT :: FenwickTree s -> Int -> Int -> ST s Int
sumFT ft l r = (-) <$> prefixSum ft r <*> prefixSum ft l
  where
    -- [0, i) の和を取得
    prefixSum (FenwickTree _ v) i = go i 0
      where
        go 0 acc = return acc
        go j acc = do
          val <- VUM.read v j
          go (j - (j .&. (-j))) (acc + val)

-- }}}

-- {{{ Seq

pushFrontSeq :: a -> Seq a -> Seq a
pushFrontSeq x xs = x <| xs
{-# INLINE pushFrontSeq #-}

pushBackSeq :: Seq a -> a -> Seq a
pushBackSeq xs x = xs |> x
{-# INLINE pushBackSeq #-}

viewFrontSeq :: Seq a -> Maybe a
viewFrontSeq Empty     = Nothing
viewFrontSeq (x :<| _) = Just x
{-# INLINE viewFrontSeq #-}

viewBackSeq :: Seq a -> Maybe a
viewBackSeq Empty     = Nothing
viewBackSeq (_ :|> x) = Just x
{-# INLINE viewBackSeq #-}

popFrontSeq :: Seq a -> Maybe (a, Seq a)
popFrontSeq Empty      = Nothing
popFrontSeq (x :<| xs) = Just (x, xs)
{-# INLINE popFrontSeq #-}

popBackSeq :: Seq b -> Maybe (Seq b, b)
popBackSeq Empty      = Nothing
popBackSeq (xs :|> x) = Just (xs, x)
{-# INLINE popBackSeq #-}

headSeq :: Seq p -> p
headSeq xs = case viewFrontSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE headSeq #-}

lastSeq :: Seq p -> p
lastSeq xs = case viewBackSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE lastSeq #-}

-- }}}

-- {{{ MadInt

-- | mod m の演算を自動で行う型
newtype ModInt = ModInt {getModInt :: Int}
  deriving (Eq, Ord, Show)

modVal :: Int
modVal = 998244353

instance Num ModInt where
  (ModInt a) + (ModInt b) = ModInt $ (a + b) `mod` modVal
  (ModInt a) * (ModInt b) = ModInt $ (a * b) `mod` modVal
  (ModInt a) - (ModInt b) = ModInt $ (a - b + modVal) `mod` modVal
  fromInteger n = ModInt $ fromIntegral (n `mod` fromIntegral modVal)

  -- 以下の3つは通常 ModInt では使わないため minimal 実装
  abs = id
  signum _ = 1

instance Fractional ModInt where
  -- 割り算 a / b は a * (b の逆元) として計算
  (ModInt a) / (ModInt b) = ModInt a * invMod (ModInt b)
  fromRational r = fromInteger (numerator r) / fromInteger (denominator r)

-- フェルマーの小定理に基づく逆元計算 (modVal が素数の場合)
-- a^(modVal-2) mod modVal
invMod :: ModInt -> ModInt
invMod (ModInt a) = powMod a (modVal - 2)

powMod :: Int -> Int -> ModInt
powMod _ 0 = ModInt 1
powMod a n
  | even n = let res = powMod a (n `div` 2) in res * res
  | otherwise = ModInt a * powMod a (n - 1)

-- }}}

-- {{{ Debug

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- }}}

----------------------------------------------------------------------

main :: IO ()
main = do
  [n, m] <- getInts
  cs <- getIntegers
  es <- replicateM n $ do
      [a, b] <- getInts
      return (a , fromIntegral b)
  let xs = A.elems $ A.accumArray @A.Array (+) (0 :: Integer) (1, m) es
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

-- {{{ IO

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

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

-- | Array要素を改行区切りで出力
printArrInLines :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInLines = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty . A.elems

-- | Array要素を空白区切りで出力
printArrInSpc :: (A.IArray a Int, Ix i) => a i Int -> IO ()
printArrInSpc = BSL.putStr . BSB.toLazyByteString . foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty . A.elems

getVecULn :: Int -> IO (VU.Vector Int)
getVecULn n = do VU.unfoldrN n (BS.readInt . BS.dropWhile (<= ' ')) <$> BS.getLine

-- | Vector要素を改行区切りで出力
printVecInLines :: VU.Vector Int -> IO ()
printVecInLines = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 '\n' <> acc) mempty

-- | Vector要素を空白区切りで出力
printVecInSpc :: VU.Vector Int -> IO ()
printVecInSpc = BSL.putStr . BSB.toLazyByteString . VU.foldr (\x acc -> BSB.intDec x <> BSB.char7 ' ' <> acc) mempty

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) (BS.filter (/= ' ') <$> BS.getLine)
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

-- |
-- GHC 9.4.5 環境向けに自作した配列要素更新関数。
-- modifyArray の代わりに使用する。
modifyArray ::
  (MArray a e m, Ix i, Monad m) =>
  -- | 可変配列
  a i e ->
  -- | インデックス
  i ->
  -- | 値を更新する関数
  (e -> e) ->
  -- | 戻り値（副作用）
  m ()
modifyArray arr idx updateFn = do
  -- 1. 現在の要素の値を読み込む (readArray)
  currentValue <- readArray arr idx

  -- 2. 更新関数を適用して新しい値を計算
  let newValue = updateFn currentValue

  -- 3. 新しい値を配列に書き込む (writeArray)
  writeArray arr idx newValue

-- 反時計回り に90度回転
rotateGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> UArray (Int, Int) e
rotateGrid grid =
  A.listArray
    newBnds
    [ grid A.! newIndex i j
      | i <- [rMin' .. rMax'],
        j <- [cMin' .. cMax']
    ]
  where
    -- 元の配列の境界
    ((rMin, cMin), (rMax, cMax)) = A.bounds grid

    -- 回転後の新しい配列の境界
    -- (r, c) -> (c, r) になるため、rとcの範囲が入れ替わる
    newBnds@((rMin', cMin'), (rMax', cMax')) = ((cMin, rMin), (cMax, rMax))

    -- (i', j') は回転後の座標
    -- (i, j) は元の座標
    -- 元の座標 (i, j) = newIndex (i', j')
    -- 反時計回り (CCW): (i', j') の要素は、元の配列の (rMax - j' + rMin, i') の値
    newIndex :: Int -> Int -> (Int, Int)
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

-- グリッドの配列から二次元累積和を構築する (速度を稼ぐため MArray を利用)
-- ((1,1), (h, w)) -> ((1, 1), (h + 1, w + 1)) になる (+1 は scanl の 0 が追加される)
prefixSumGridArray :: UArray (Int, Int) Int -> UArray (Int, Int) Int
prefixSumGridArray as = runSTUArray $ do
  s <- newArray b (0 :: Int)

  -- 元の値を s の対応する (i+1, j+1) にコピー
  for_ (range (A.bounds as)) $ \(i, j) -> do
    writeArray s (i + 1, j + 1) (as A.! (i, j))

  -- 行方向の累積和 (i=lh..uh+1, j=lw..uw)
  for_ [(i, j) | i <- [lh .. uh + 1], j <- [lw .. uw]] $ \(i, j) -> do
    x <- readArray s (i, j)
    Main.modifyArray s (i, j + 1) (+ x)

  -- 列方向の累積和 (j=lw..uw+1, i=lh..uh)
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

-- | Count the number of elements satisfying a predicate
countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

-- }}}

-- {{{ Binary Search

-- | 左が false / 右が true で境界を引く
bisect :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect (ng, ok) f
  | abs (ok - ng) == 1 = (ng, ok)
  | f m = bisect (ng, m) f
  | otherwise = bisect (m, ok) f
  where
    m = (ok + ng) `div` 2

-- | 左が true / 右が false で境界を引く
bisect2 :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect2 (ok, ng) f
  | abs (ng - ok) == 1 = (ok, ng)
  | f m = bisect2 (m, ng) f
  | otherwise = bisect2 (ok, m) f
  where
    m = (ok + ng) `div` 2

-- | 左が false / 右が true で境界を引く
bisectM :: (Monad m, Integral a) => (a, a) -> (a -> m Bool) -> m (a, a)
bisectM (ng, ok) f
  | abs (ok - ng) == 1 = return (ng, ok)
  | otherwise = do
      x <- f mid
      if x
        then bisectM (ng, mid) f
        else bisectM (mid, ok) f
  where
    mid = (ok + ng) `div` 2

lookupGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGE x xs = do
  idx <- boundGE x xs
  return (xs A.! idx)

lookupGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGT x xs = do
  idx <- boundGT x xs
  return (xs A.! idx)

lookupLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLT x xs = do
  idx <- boundLT x xs
  return (xs A.! idx)

lookupLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLE x xs = do
  idx <- boundLE x xs
  return (xs A.! idx)

boundGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGE x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ok > ub then Nothing else Just ok

boundGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGT x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ok > ub then Nothing else Just ok

boundLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLT x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ng < lb then Nothing else Just ng

boundLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLE x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ng < lb then Nothing else Just ng

-- }}}

-- {{{ Shakutori

-- | Code borrowed from 4tsuzuru on Zenn: "Haskellでしゃくとり法を攻略する"
-- | https://zenn.dev/osushi0x/articles/e5bd9fe60abee4
shakutori ::
  (a -> b -> Bool) -> -- 条件 p
  (b -> a -> b) -> -- 右端を伸ばす演算 op
  (b -> a -> b) -> -- 左端を縮める演算 invOp
  b -> -- 初期値 identity
  [a] -> -- 入力リスト as
  [Int] -- 条件を満たす部分列の長さのリスト
shakutori p op invOp identity as = go as as 0 identity
  where
    -- 右端が空になったら、左端を1つ縮める
    go lls@(l : ls) [] len res = len : go ls [] (len - 1) (invOp res l)
    go lls@(l : ls) rrs@(r : rs) len res
      -- 条件 p を満たすなら、右端を1つ伸ばす
      | p r res = go lls rs (len + 1) (op res r)
      -- 長さが0であれば、スキップする
      | len == 0 = 0 : go ls rs 0 identity
      -- 条件 p を満たさないなら、左端を1つ縮める
      | otherwise = len : go ls rrs (len - 1) (invOp res l)
    go _ _ _ _ = []

-- }}}

-- {{{ BFS

-- | Breadth First Search
-- | O(V + E)
bfs :: (Ix v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfs nextVs initDist b v0s = runSTUArray $ do
  dist <- newArray b initDist
  -- Set the initial distances
  forM_ v0s $ uncurry (writeArray dist)
  -- Manage the queue as a list
  let initialQueue = [v0 | (v0, _) <- v0s]
  aux initialQueue dist
  return dist
  where
    aux [] _ = return () -- Exit if the queue is empty
    aux (v : queue) dist = do
      d <- readArray dist v
      -- Enumerate unvisited vertices
      us <- filterM (fmap (== initDist) . readArray dist) (nextVs v)
      -- Set the distances of the unvisited vertices
      forM_ us $ \u -> do
        writeArray dist u (d + 1)
      aux (queue ++ us) dist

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

--- }}}

-- {{{ UnionFind

{-- IO UnionFind --}

-- UnionFind data type
data UnionFind a v = UnionFind
  { parentUF :: a v v, -- Parent array
    sizeUF   :: IOUArray v Int, -- Size array
    edgesUF  :: IOUArray v Int, -- Edge count array
    countUF  :: IORef Int, -- 連結成分数 (追加)
    repUF    :: v -- Representative element
  }

-- Create a new UnionFind structure
newUF :: (MArray a v IO, Ix v) => (v, v) -> v -> IO (UnionFind a v)
newUF (l, u) rep = do
  parent <- newArray (l, u) rep
  size <- newArray (l, u) 1
  edges <- newArray (l, u) 0
  -- 初期状態の連結成分数は要素数と一致
  count <- newIORef (rangeSize (l, u))
  return $ UnionFind parent size edges count rep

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
      count = countUF uf

  x' <- rootUF uf x
  y' <- rootUF uf y

  if x' == y'
    then do
      edgesX <- readArray edges x'
      writeArray edges x' (edgesX + 1)
    else do
      -- 異なる親が統合されるので、連結成分数を1減らす
      modifyIORef' count (subtract 1)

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

-- 連結成分数を取得 O(1)
getCountUF :: UnionFind a v -> IO Int
getCountUF uf = readIORef (countUF uf)

-- (以下、既存の関数はそのまま)
isConnectedUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> v -> IO Bool
isConnectedUF uf x y = (==) <$> rootUF uf x <*> rootUF uf y

getSizeUF :: (MArray a v IO, Ix v) => UnionFind a v -> v -> IO Int
getSizeUF uf@UnionFind {sizeUF} x = do
  y <- rootUF uf x
  readArray sizeUF y

-- }}}

-- {{{ DP

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( A.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumDP f combine initial (l, u) v0s xs =
  let dp = A.accumArray combine initial (l, u) v0s
   in foldl' transition dp xs
  where
    transition dp x =
      A.accum combine dp $
        concatMap (filter (inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

-- 畳み込みDP
-- 時間的遷移時に、状態空間は前の状態を引き継がず都度リセットされる (accumArray)
-- ex) accumArrayDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumArrayDP ::
  ( A.IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumArrayDP f combine initial (l, u) v0s xs =
  let dp = A.accumArray combine initial (l, u) v0s
   in foldl' transition dp xs
  where
    transition dp x =
      A.accumArray combine initial (l, u) $
        concatMap (filter (inRange (A.bounds dp) . fst) . (`f` x)) (A.assocs dp)
      where
        !_ = dbg ("dp", [(v, acc) | (v, acc) <- A.assocs dp, acc /= initial])

-- }}}

-- {{{ Number

-- 上限 m までの素数をリストで返す
primes :: Int -> [Int]
primes m = 2 : [i * 2 + 1 | (i, True) <- A.assocs $ sieveUA m]

-- 内部的なふるい関数（奇数のみを扱う最適化済み）
sieveUA :: Int -> UArray Int Bool
sieveUA top = runSTUArray $ do
  let m = (top - 1) `div` 2
      r = floor . sqrt $ fromIntegral top + 1

  -- 全てTrue（素数候補）で初期化
  sieve <- newArray (1, m) True

  -- ふるい落とし処理
  forM_ [1 .. r `div` 2] $ \i -> do
    isPrime <- readArray sieve i
    when isPrime $ do
      -- 2*i*(i+1) は (2i+1)^2 に対応するインデックス
      -- 2*i+1 は (2i+1)*2 に対応するステップ（奇数倍のみ）
      forM_ [2 * i * (i + 1), 2 * i * (i + 2) + 1 .. m] $ \j -> do
        writeArray sieve j False
  return sieve

-- | Convert a number into its digits in a given base (most significant digit first)
digitsInBase :: Int -> Int -> [Int]
digitsInBase _ 0 = [0]
digitsInBase base n = go n []
  where
    b = base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (r : acc)

-- | Convert a list of digits in a given base (most significant digit first) into a number
fromDigitsInBase :: (Foldable t, Num a) => a -> t a -> a
fromDigitsInBase base = foldl' (\acc i -> acc * base + i) 0

-- }}}

-- {{{ Buffer
--
{-- Data.Buffer --}

-- from https://github.com/cojna/iota/blob/master/src/Data/Buffer.hs
data Buffer s a = Buffer
  { bufferVars         :: !(VUM.MVector s Int),
    internalBuffer     :: !(VUM.MVector s a),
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

-- }}}

-- {{{ Fenwink Tree

{-- Fenwick Tree --}

data FenwickTree s = FenwickTree
  { size :: Int,
    tree :: VUM.MVector s Int
  }

-- | Fenwick Tree を初期化する。
-- | O(n)
newFenwickTree :: Int -> ST s (FenwickTree s)
newFenwickTree n = FenwickTree n <$> VUM.replicate (n + 1) 0

-- | idx 番目の要素に val を加える。
-- | 0-indexed で受け取り、内部で 1-indexed に変換して処理。
-- | O(log n)
addFT :: FenwickTree s -> Int -> Int -> ST s ()
addFT (FenwickTree n v) idx val = go (idx + 1)
  where
    go i
      | i > n = return ()
      | otherwise = VUM.modify v (+ val) i >> go (i + (i .&. (-i)))

-- | 半開区間 [l, r) の和を取得する。
-- | O(log n)
sumFT :: FenwickTree s -> Int -> Int -> ST s Int
sumFT ft l r = (-) <$> prefixSum ft r <*> prefixSum ft l
  where
    -- [0, i) の和を取得
    prefixSum (FenwickTree _ v) i = go i 0
      where
        go 0 acc = return acc
        go j acc = do
          val <- VUM.read v j
          go (j - (j .&. (-j))) (acc + val)

-- }}}

-- {{{ Seq

pushFrontSeq :: a -> Seq a -> Seq a
pushFrontSeq x xs = x <| xs
{-# INLINE pushFrontSeq #-}

pushBackSeq :: Seq a -> a -> Seq a
pushBackSeq xs x = xs |> x
{-# INLINE pushBackSeq #-}

viewFrontSeq :: Seq a -> Maybe a
viewFrontSeq Empty     = Nothing
viewFrontSeq (x :<| _) = Just x
{-# INLINE viewFrontSeq #-}

viewBackSeq :: Seq a -> Maybe a
viewBackSeq Empty     = Nothing
viewBackSeq (_ :|> x) = Just x
{-# INLINE viewBackSeq #-}

popFrontSeq :: Seq a -> Maybe (a, Seq a)
popFrontSeq Empty      = Nothing
popFrontSeq (x :<| xs) = Just (x, xs)
{-# INLINE popFrontSeq #-}

popBackSeq :: Seq b -> Maybe (Seq b, b)
popBackSeq Empty      = Nothing
popBackSeq (xs :|> x) = Just (xs, x)
{-# INLINE popBackSeq #-}

headSeq :: Seq p -> p
headSeq xs = case viewFrontSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE headSeq #-}

lastSeq :: Seq p -> p
lastSeq xs = case viewBackSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE lastSeq #-}

-- }}}

-- {{{ MadInt

-- | mod m の演算を自動で行う型
newtype ModInt = ModInt {getModInt :: Int}
  deriving (Eq, Ord, Show)

modVal :: Int
modVal = 998244353

instance Num ModInt where
  (ModInt a) + (ModInt b) = ModInt $ (a + b) `mod` modVal
  (ModInt a) * (ModInt b) = ModInt $ (a * b) `mod` modVal
  (ModInt a) - (ModInt b) = ModInt $ (a - b + modVal) `mod` modVal
  fromInteger n = ModInt $ fromIntegral (n `mod` fromIntegral modVal)

  -- 以下の3つは通常 ModInt では使わないため minimal 実装
  abs = id
  signum _ = 1

instance Fractional ModInt where
  -- 割り算 a / b は a * (b の逆元) として計算
  (ModInt a) / (ModInt b) = ModInt a * invMod (ModInt b)
  fromRational r = fromInteger (numerator r) / fromInteger (denominator r)

-- フェルマーの小定理に基づく逆元計算 (modVal が素数の場合)
-- a^(modVal-2) mod modVal
invMod :: ModInt -> ModInt
invMod (ModInt a) = powMod a (modVal - 2)

powMod :: Int -> Int -> ModInt
powMod _ 0 = ModInt 1
powMod a n
  | even n = let res = powMod a (n `div` 2) in res * res
  | otherwise = ModInt a * powMod a (n - 1)

-- }}}

-- {{{ Debug

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- }}}

----------------------------------------------------------------------

main :: IO ()
main = do
  [n, m] <- getInts
  cs <- getIntegers
  es <- replicateM n $ do
      [a, b] <- getInts
      return (a , fromIntegral b)
  let xs = A.elems $ A.accumArray @A.Array (+) (0 :: Integer) (1, m) es
      ans = sum $ zipWith min cs xs
  print ans
      ans = sum $ zipWith min cs xs
  print ans
