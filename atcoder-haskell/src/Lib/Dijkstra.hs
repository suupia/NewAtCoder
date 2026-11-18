module Lib.Dijkstra where

import           Control.Monad
import           Control.Monad.ST
import qualified Data.Array.IArray  as A
import           Data.Array.ST
import           Data.Array.Unboxed (UArray)
import           Data.Ix            (Ix)
import qualified Data.Set           as Set

-- | ダイクストラ法 (Data.Set による優先度付きキュー)
-- Time: O((V + E) log V), Space: O(V + E)
dijkstra ::
  (Ix v) =>
  (v -> [(v, Int)]) -> -- 隣接状態と重み
  (v, v) ->          -- 頂点の範囲 (bounds)
  v ->               -- 始点
  UArray v Int
dijkstra nextStates bnds start = runSTUArray $ do
  -- INF 初期化 (maxBound :: Int)
  dist <- newArray bnds maxBound
  writeArray dist start 0

  let go !pq
        | Set.null pq = pure ()
        | otherwise = do
            let ((d, u), pq') = Set.deleteFindMin pq
            du <- readArray dist u
            if d > du
              then go pq'
              else do
                pq'' <- foldM (relax u d) pq' (nextStates u)
                go pq''

      relax u d acc (v, w) = do
        let d' = d + w
        dv <- readArray dist v
        if d' < dv
          then do
            writeArray dist v d'
            pure $ Set.insert (d', v) acc
          else pure acc

  go (Set.singleton (0, start))
  pure dist

dijkstraWithPrev ::
  (Ix v) =>
  (v -> [(v, Int)]) ->
  (v, v) ->
  v ->
  (UArray v Int, A.Array v v)
dijkstraWithPrev nextStates bnds start = runST $ do
  -- STUArray と STArray を別々に作成して型の曖昧性を回避
  dist <- newSTUArray bnds maxBound
  prev <- newSTArray bnds start
  writeArray dist start 0

  let go !pq
        | Set.null pq = pure ()
        | otherwise = do
            let ((d, u), pq') = Set.deleteFindMin pq
            du <- readArray dist u
            if d > du
              then go pq'
              else do
                pq'' <- foldM (relax u d) pq' (nextStates u)
                go pq''

      relax u d acc (v, w) = do
        let d' = d + w
        dv <- readArray dist v
        if d' < dv
          then do
            writeArray dist v d'
            writeArray prev v u
            pure $ Set.insert (d', v) acc
          else pure acc

  go (Set.singleton (0, start))
  dRes <- freeze dist
  pRes <- freeze prev
  pure (dRes, pRes)
  where
    -- 型を確定させるためのヘルパー
    newSTUArray :: (Ix i) => (i, i) -> Int -> ST s (STUArray s i Int)
    newSTUArray = newArray
    
    newSTArray :: (Ix i) => (i, i) -> a -> ST s (STArray s i a)
    newSTArray = newArray

-- | 始点 s から 終点 t までの経路を復元する
reconstructPath :: (Ix v, Eq v) => A.Array v v -> v -> v -> [v]
reconstructPath prev start target = go target []
  where
    go v acc
      | v == start = start : acc
      | otherwise = go (prev A.! v) (v : acc)
