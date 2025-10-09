{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Data.Array.IO
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- pc[i] = バージョン i の台数（初期は i=1..n が 1、0 は番兵として 0）
-- o     = まだ存在する最古のバージョン
processQueries :: IOUArray Int Int -> Int -> [(Int, Int)] -> IO ()
processQueries _ _ [] = return ()
processQueries pc o ((x,y):qs) = do
  (res, o') <- go o 0
  print res
  processQueries pc o' qs
  where
    go :: Int -> Int -> IO (Int, Int)
    go curO acc
      | curO > x  = return (acc, curO)
      | otherwise = do
          c <- readArray pc curO
          when (c /= 0) $ do
            cy <- readArray pc y
            writeArray pc y (cy + c)
            -- pc[curO] を 0 に書き戻す必要はない（以後参照しない）ので省略可
          go (curO + 1) (acc + c)

main :: IO ()
main = do
  [n,q] <- getInts
  -- 0..n の配列を作り、0 は 0、1..n は 1 にする
  pc <- newArray (0,n) 1 :: IO (IOUArray Int Int)
  writeArray pc 0 0

  xys <- replicateM q $ do
    [x,y] <- getInts
    return (x,y)

  -- 最古バージョン o=1 から開始
  processQueries pc 1 xys
