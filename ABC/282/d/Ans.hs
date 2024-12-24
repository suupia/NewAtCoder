{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.IO
import Data.Array.Unboxed 

-- 入力取得
getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = (\[x, y] -> (x, y)) <$> getInts

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, m] <- getInts
  uvs <- replicateM m getTuple

  let g = graph2 (1, n) uvs

  cs <- componentsM (g !) (bounds g) [1 .. n]

  let total = nc2 n
      x =
        sum
          [ nc2 red + nc2 blue
            | vs <- cs,
              let red = countBy snd vs
                  blue = countBy (not . snd) vs
          ]
      ans = total - m - x

  if all (isBipartite n (g !)) cs
    then print ans
    else print (0 :: Int) 

-- 辺からグラフを構築
graph2 :: Ix i => (i, i) -> [(i, i)] -> Array i [i]
graph2 b edges = accumArray (flip (:)) [] b (edges ++ map swap edges)
  where
    swap (x, y) = (y, x)

-- 二項係数 nC2
nc2 :: Int -> Int
nc2 x = x * (x - 1) `div` 2

-- 指定した条件を満たす要素の個数をカウント
countBy :: (a -> Bool) -> [a] -> Int
countBy p = length . filter p

{-- Bipartite Graph --}

-- 二部グラフ彩色 DFS
dfsM :: (MArray a Bool m, Ix v) => (v -> [v]) -> a v Bool -> [(v, Bool)] -> (v, Bool) -> m [(v, Bool)]
dfsM nextStates visited path (v, color) = do
  writeArray visited v True
  foldM f ((v, color) : path) (nextStates v)
  where
    f context u = do
      seen <- readArray visited u
      if seen
        then return context
        else dfsM nextStates visited context (u, not color)

-- 連結成分ごとに分割した頂点リストを返す。また彩色されている
componentsM :: (MArray IOUArray Bool m, Foldable t, Ix v) => (v -> [v]) -> (v, v) -> t v -> m [[(v, Bool)]]
componentsM nextStates b vs = do
  visited <- newArray @IOUArray b False
  foldM (f visited) [] vs
  where
    f visited cs v = do
      seen <- readArray visited v
      if seen
        then return cs
        else do
          path <- dfsM nextStates visited [] (v, True)
          return (path : cs)

-- 二部グラフ判定
-- グラフの隣接頂点の色が全て親頂点とは色が違えば二部グラフになっている
isBipartite :: (Foldable t, Eq a, IArray UArray a, Ix i, Num i) => i -> (i -> t i) -> [(i, a)] -> Bool
isBipartite n nextStates colored = do
  let cs = array @UArray (1, n) colored
  all
    ( \(v, color) ->
        all (\u -> cs ! u /= color) (nextStates v)
    )
    colored
