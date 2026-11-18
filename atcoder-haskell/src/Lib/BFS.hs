module Lib.BFS where

import           Control.Monad
import           Control.Monad.ST
import           Data.Array.ST
import           Data.Array.Unboxed  (UArray)
import           Data.Foldable
import           Data.Ix             (Ix, rangeSize)
import qualified Data.Vector.Unboxed.Mutable as VUM
import           Lib.Buffer

-- | 幅優先探索 (リストキュー版)
-- Time: O(V + E), Space: O(V)
bfs :: (Ix v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfs nextStates initial bnds v0s = runSTUArray $ do
  -- 距離配列を初期化
  dist <- newArray bnds initial

  -- 始点の設定
  forM_ v0s $ uncurry (writeArray dist)

  -- front と rear による軽量キュー
  let go [] [] = pure ()
      go [] rear = go (reverse rear) []
      go (u:front) rear = do
        d <- readArray dist u
        let ns = nextStates u

        -- 未訪問 (値が initial のまま) の頂点を抽出
        unvisitedNs <- filterM (\v -> do
            val <- readArray dist v
            pure (val == initial)
          ) ns

        -- 距離を更新し、rear（次ターンのキュー）に追加
        forM_ unvisitedNs $ \v -> writeArray dist v (d + 1)
        let nextRear = foldl' (flip (:)) rear unvisitedNs

        go front nextRear

  -- 初期キューは始点のリスト
  go (map fst v0s) []
  pure dist

-- | Breadth First Search (In-place update for both visited and dist)
-- 外部で作成された visited 配列と dist 配列を両方受け取り、In-place に更新する。
-- 関数内部でのアロケーションが一切発生しないため、複数回呼び出しても高速（O(V' + E')）。
-- すでに visited が True の頂点はスキップされる。
bfsInplace :: (Ix v) => STUArray s v Bool -> STUArray s v Int -> (v -> [v]) -> [(v, Int)] -> ST s ()
bfsInplace visited dist nextStates v0s = do
  -- 始点の設定 (visited と dist の両方を更新)
  forM_ v0s $ \(v, d) -> do
    writeArray visited v True
    writeArray dist v d

  let go [] [] = pure ()
      go [] rear = go (reverse rear) []
      go (u:front) rear = do
        d <- readArray dist u
        let ns = nextStates u

        -- visited 配列を見て未訪問のものを抽出
        unvisitedNs <- filterM (\v -> do
            isV <- readArray visited v
            pure (not isV)
          ) ns

        -- visited を True にし、距離を dist に書き込む
        forM_ unvisitedNs $ \v -> do
          writeArray visited v True
          writeArray dist v (d + 1)

        let nextRear = foldl' (flip (:)) rear unvisitedNs
        go front nextRear

  go (map fst v0s) []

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
