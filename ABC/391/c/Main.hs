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
import Data.Array.IO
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

f flag = if flag then 1 else 0

main :: IO ()
main = do 
  [n, q] <- getInts
  queries <- replicateM q getInts
  
  initHatoPoss <- newListArray (1, n) [1..n] :: IO (IOUArray Int Int)
  initHatoCounts <- newListArray (1, n) (repeat 1) :: IO (IOUArray Int Int)

  foldM_ (\(hatoPoss, hatoCounts, ans :: Int) query -> do
    case query of
      [1, p, postHatoPos] -> do
        preHatoPos <- readArray hatoPoss p
        preCountBefore <- readArray hatoCounts preHatoPos 
        preCountAfter <- readArray hatoCounts postHatoPos 
        let preDupCount = f (preCountBefore > 1) + f (preCountAfter > 1)
        let !_ = dbg ("preCountBefore", preCountBefore, "preCountAfter", preCountAfter, "preDupCount", preDupCount)

        writeArray hatoPoss p postHatoPos 
        writeArray hatoCounts preHatoPos (preCountBefore - 1) 
        writeArray hatoCounts postHatoPos (preCountAfter + 1)

        postCountBefore <- readArray hatoCounts preHatoPos 
        postCountAfter <- readArray hatoCounts postHatoPos 
        let postDupCount = f (postCountBefore > 1) + f (postCountAfter > 1)
        let !_ = dbg ("postCountBefore", postCountBefore, "postCountAfter", postCountAfter, "postDupCount", postDupCount)

        let diff = postDupCount - preDupCount
        let nextAns = ans + diff
        let !_ = dbg ("diff", diff, "nextAns", nextAns)
        return (hatoPoss, hatoCounts, nextAns)
      [2] -> do
        print ans
        return (hatoPoss, hatoCounts, ans)
      _ -> error "invalid query"
    ) (initHatoPoss, initHatoCounts, 0) queries



-- f flag = if flag then 1 else 0
-- 
-- main :: IO ()
-- main = do 
--   [n, q] <- getInts
--   queries <- replicateM q getInts
--   
--   let initHatoPoss = listArray (1, n) [1..n] :: UArray Int Int
--   let initHatoCounts = listArray (1, n) (repeat 1) :: UArray Int Int
-- 
--   foldM_ (\(hatoPoss, hatoCounts, ans :: Int) query -> do
--     case query of
--       [1, p, h] -> do
--         let preCountBefore = hatoCounts ! (hatoPoss ! p) 
--         let preCountAfter = hatoCounts ! h 
--         let preDupCount = f (preCountBefore > 1) + f (preCountAfter > 1)
--         let !_ = dbg ("preCountBefore", preCountBefore, "preCountAfter", preCountAfter, "preDupCount", preDupCount)
-- 
--         let hatoPoss' = hatoPoss // [(p, h)]
--         let hatoCounts' = hatoCounts // [(hatoPoss ! p, preCountBefore - 1), (hatoPoss' ! p, preCountAfter + 1)]
--         let !_ = dbg ("hatoPoss'", hatoPoss', "hatoCounts'", hatoCounts')
-- 
--         let postCountBefore = hatoCounts' ! (hatoPoss ! p)
--         let postCountAfter = hatoCounts' ! h
--         let postDupCount = f (postCountBefore > 1) + f (postCountAfter > 1)
--         let !_ = dbg ("postCountBefore", postCountBefore, "postCountAfter", postCountAfter, "postDupCount", postDupCount)
-- 
--         let diff = postDupCount - preDupCount
--         let nextAns = ans + diff
--         let !_ = dbg ("diff", diff, "nextAns", nextAns)
--         return (hatoPoss', hatoCounts', nextAns)
--       [2] -> do
--         print ans
--         return (hatoPoss, hatoCounts, ans)
--       _ -> error "invalid query"
--     ) (initHatoPoss, initHatoCounts, 0) queries
