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

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

countBy :: (Foldable t) => (e -> Bool) -> t e -> Int
countBy predicate = foldr (\a acc -> if predicate a then acc + 1 else acc) 0

nc2 :: Int -> Int
nc2 x = x * (x - 1) `div` 2

buildGraph :: Ix i => (i, i) -> [(i, i)] -> Array i [i]
buildGraph bound edges = accumArray (flip (:)) [] bound (edges ++ map swap edges)
  where
    swap (x, y) = (y, x)

dfsM :: (MArray a Bool m, Ix v) => (v -> [v]) -> a v Bool -> [(v, Bool)] -> (v, Bool) -> m [(v, Bool)]
dfsM nextVs visited path (v, color) = do
  writeArray visited v True
  foldM f ((v, color) : path) (nextVs v)
  where
    f context u = do
      seen <- readArray visited u
      if seen 
        then return context
        else dfsM nextVs visited context (u, not color) 


-- 連結成分ごとに分割し、採食された頂点リストを返す。
componentsM :: (MArray IOUArray Bool m, Foldable t, Ix v) => (v -> [v]) -> (v, v) -> t v -> m [[(v, Bool)]]
componentsM nextVs b vs = do
  visited <- newArray @IOUArray b False
  foldM (f visited) [] vs
  where
    f visited cs v = do
      seen <- readArray visited v
      if seen 
        then return cs
        else do
          path <- dfsM nextVs visited [] (v, False)
          return (path : cs)

-- 二部グラフの判定
-- グラフの隣接頂点の色が全て親頂点とは色が異なれば二部グラフになっている。
isBipartite :: (Foldable t, Eq a, IArray UArray a, Ix i, Num i) => i -> (i -> t i) -> [(i, a)] -> Bool
isBipartite n nextVs colored = do
  let cs = array @UArray (1, n) colored
  all
    (\(v, color) -> all (\u -> cs ! u /= color) (nextVs v))
    colored

{-- Main --}

main :: IO ()
main = do
  [n, m] <- getInts
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u, v) 
  let graph = buildGraph (1, n) uvs 
  components <- componentsM (graph !) (bounds graph) [1 .. n]
  let total = nc2 n
      sameColorPairCount = 
        sum 
          [ nc2 black + nc2 white
            | vs <- components,
              let black = countBy snd vs
                  white = countBy (not . snd) vs
          ]
      ans = total - m - sameColorPairCount

  if all (isBipartite n (graph !)) components
    then print ans
    else print (0 :: Int)
