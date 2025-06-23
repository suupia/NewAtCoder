{-# LANGUAGE CPP #-}
import           Control.Monad
import           Data.Array.IO         (IOUArray, newArray, readArray, writeArray)
import           Data.Array.Unboxed    (Array, accumArray, (!))
import qualified Data.ByteString.Char8 as BS
import           Data.Char             (isSpace)
import           Data.List             (unfoldr)
import           Debug.Trace           (traceShow)

-- -------- 入力ユーティリティ --------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- -------- メイン --------
main :: IO ()
main = do
  [h, w, n] <- getInts
  coords <- replicateM n $ do [x, y] <- getInts; pure (x, y)

  -- 行 / 列ごとに属するゴミ index をリスト化
  let indexed   = zip [0 ..] coords
      rowPairs  = [(x, idx) | (idx, (x, _)) <- indexed]
      colPairs  = [(y, idx) | (idx, (_, y)) <- indexed]
      rowB      = accumArray (flip (:)) [] (1, h) rowPairs :: Array Int [Int]
      colB      = accumArray (flip (:)) [] (1, w) colPairs :: Array Int [Int]

  [q]     <- getInts
  queries <- replicateM q $ do [t, p] <- getInts; pure (t, p)

  answers <- processQueries h w n rowB colB queries
  mapM_ print answers

-- -------- クエリ処理 --------
processQueries
  :: Int -> Int -> Int
  -> Array Int [Int] -> Array Int [Int]
  -> [(Int,Int)] -> IO [Int]
processQueries h w n rowB colB qs = do
  rowQ <- newArray (1, h) False :: IO (IOUArray Int Bool)
  colQ <- newArray (1, w) False :: IO (IOUArray Int Bool)
  used <- newArray (0, n-1) False :: IO (IOUArray Int Bool)

  let handle flags bucket p = do
        done <- readArray flags p
        if done then pure 0 else do
          writeArray flags p True
          foldM (\c idx -> do
                    u <- readArray used idx
                    if u then pure c
                         else writeArray used idx True >> pure (c+1))
                0 bucket

      step (t,p) = if t == 1
                   then handle rowQ (rowB ! p) p
                   else handle colQ (colB ! p) p

  mapM step qs
