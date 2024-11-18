-- {{{ Pragmas
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE CPP #-}
-- }}}

-- {{{ Imports
import Control.Applicative
import Control.Exception
import Control.Monad
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Array.IArray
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


{-- Main --}

type PositionMap = IM.IntMap IS.IntSet

-- クエリを処理
processQuery :: PositionMap -> PositionMap -> Int -> Int -> (Int, Int) -> (Char, Int) -> (Int, Int)
processQuery rowMap colMap h w (curRow, curCol) (c, l)
    | c == 'U' = (moveUp curRow curCol colMap l, curCol)
    | c == 'D' = (moveDown curRow curCol colMap l h, curCol)
    | c == 'L' = (curRow, moveLeft curRow curCol rowMap l)
    | c == 'R' = (curRow, moveRight curRow curCol rowMap l w)
    | otherwise = (curRow, curCol)

-- 上方向に移動
moveUp :: Int -> Int -> PositionMap -> Int -> Int
moveUp curRow curCol colMap l =
    let lb = fromMaybe 0 $ do
            colObstacles <- IM.lookup curCol colMap
            let (below, _) = IS.split curRow colObstacles
            case IS.toDescList below of
                (maxBelow:_) -> Just maxBelow
                [] -> Nothing
    in max (curRow - l) (lb + 1)

-- 下方向に移動
moveDown :: Int -> Int -> PositionMap -> Int -> Int -> Int
moveDown curRow curCol colMap l h =
    let ub = fromMaybe (h + 1) $ do
            colObstacles <- IM.lookup curCol colMap
            IS.lookupGE (curRow + 1) colObstacles
    in min (curRow + l) (ub - 1)

-- 左方向に移動
moveLeft :: Int -> Int -> PositionMap -> Int -> Int
moveLeft curRow curCol rowMap l =
    let lb = fromMaybe 0 $ do
            rowObstacles <- IM.lookup curRow rowMap
            let (below, _) = IS.split curCol rowObstacles
            case IS.toDescList below of
                (maxBelow:_) -> Just maxBelow
                [] -> Nothing
    in max (curCol - l) (lb + 1)

-- 右方向に移動
moveRight :: Int -> Int -> PositionMap -> Int -> Int -> Int
moveRight curRow curCol rowMap l w =
    let ub = fromMaybe (w + 1) $ do
            rowObstacles <- IM.lookup curRow rowMap
            IS.lookupGE (curCol + 1) rowObstacles
    in min (curCol + l) (ub - 1)

-- main 関数
main :: IO ()
main = do
    -- 入力
    [h, w, startRow, startCol] <- getInts
    n <- getInt
    obstacles <- mapM (\_ -> do [x, y] <- getInts; return (x, y)) [1..n]
    
    -- 障害物をマップに格納
    let rowMap = foldr (\(x, y) -> IM.insertWith IS.union x (IS.singleton y)) IM.empty obstacles
    let colMap = foldr (\(x, y) -> IM.insertWith IS.union y (IS.singleton x)) IM.empty obstacles

    -- クエリを読み取る
    q <- getInt
    queries <- mapM (\_ -> do
        line <- getLine
        let c = head line
        let d = read (tail line) :: Int
        return (c, d)
        ) [1..q]

    -- 処理
    let initialState = (startRow, startCol)
    let results = scanl (processQuery rowMap colMap h w) initialState queries
    
    -- 出力
    mapM_ (\(curRow, curCol) -> putStrLn $ show curRow ++ " " ++ show curCol) (tail results)
