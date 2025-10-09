{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Debug.Trace           (traceShow)

-- 追加
import qualified Data.Vector.Unboxed.Mutable as UM
import           Data.IORef
import           System.IO

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- DSU: 親配列 (parent) に対する find（経路圧縮）
findP :: UM.IOVector Int -> Int -> IO Int
findP parent v = do
  p <- UM.read parent v
  if p == v then return v
  else do r <- findP parent p
          UM.write parent v r
          return r

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  [n, q] <- getInts

  -- parent: 1..N+1（N+1 は番兵）
  parent <- UM.new (n + 2)
  forM_ [1 .. n+1] $ \i -> UM.write parent i i

  -- cnt[v]: バージョン v の台数（初期は 1）、番兵は 0
  cnt <- UM.new (n + 2)
  forM_ [1 .. n] $ \i -> UM.write cnt i 1
  UM.write cnt (n+1) 0

  -- クエリを1行ずつ処理（メモリ節約・速い）
  forM_ [1..q] $ \_ -> do
    [x, y] <- getInts
    sumRef <- newIORef (0 :: Int)

    -- 1..X の未処理値を DSU でスキップしつつ回収
    let loop = do
          v0 <- findP parent 1
          if v0 > x
            then return ()
            else do
              c <- UM.read cnt v0
              when (c /= 0) $ do
                modifyIORef' sumRef (+ c)
                UM.write cnt v0 0
              -- union(v0, v0+1): v0 の親を find(v0+1) に付け替え
              nv <- findP parent (v0 + 1)
              UM.write parent v0 nv
              loop
    loop

    s <- readIORef sumRef
    -- 収集した台数を Y に集約
    when (s /= 0) $ do
      cy <- UM.read cnt y
      UM.write cnt y (cy + s)

    print s
