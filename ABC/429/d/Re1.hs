{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import qualified Data.List as L
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import           Control.Monad
import           Debug.Trace (traceShow)

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- {{{ IO
getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine
-- }}}

-- {{{ Run Length Encoding
rle :: (Eq a) => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . L.group
-- }}}

-- | lowerBound lo hi f
--   Find the smallest value x ∈ [lo, hi) such that f x == True.
--   If no such x exists, returns hi.
--   ex) x x o o o
lowerBound :: (Integral a) => a -> a -> (a -> Bool) -> a
lowerBound lo hi f = go lo hi
  where
    go l r
      | l >= r    = r
      | otherwise =
          let m = (l + r) `div` 2
          in if f m
                then go l m       -- shrink right if True
                else go (m + 1) r -- move right if False


-- | upperBound lo hi f
--   Find the largest value x ∈ [lo, hi) such that f x == True.
--   If all are False, returns lo - 1.
--   ex) o o o x x
upperBound :: (Integral a) => a -> a -> (a -> Bool) -> a
upperBound lo hi f = go lo hi
  where
    go l r
      | l + 1 == r = l
      | otherwise  =
          let m = (l + r) `div` 2
          in if f m
                then go m r       -- move right while True
                else go l m       -- shrink right if False

lowerBoundDiff :: (Ord a, Num a, VU.Unbox a) =>
                    VU.Vector a -> Int -> Int -> Int -> a -> Int
lowerBoundDiff ws i lo hi c = lowerBound lo hi (\j -> ws VU.! j - ws VU.! i >= c)
    

main :: IO ()
main = do
  [n, m, c] <- getInts
  asList <- getInts
  -- as: Unboxed に詰めて in-place sort
  let as0 = VU.fromListN n asList
      as  = VU.modify VAIT.sort as0

  -- RLE: VU.group → (pos,count) の Unboxed ベクタ化
  let grps :: V.Vector (VU.Vector Int)
      grps = V.fromList (VU.group as)
      k = V.length grps
      poss = VU.generate k (\i -> VU.head (grps V.! i))
      cnts = VU.generate k (\i -> VU.length (grps V.! i))

  -- 2周ぶんの累積和（長さ 2k+1）
  let cnts2 = VU.fromList (VU.toList cnts ++ VU.toList cnts)--VU.concat [cnts, cnts]
      ws    = VU.scanl' (+) 0 cnts2  -- len = 2k+1
      hiWs  = VU.length ws - 1       -- = 2k

  -- 各 i について j を二分探索
  let cs = VU.generate k $ \i ->
             lowerBoundDiff ws i (i+1) hiWs c

  -- gap の計算（k 要素）
  let gaps = VU.generate k $ \i ->
               if i == 0
                 then poss VU.! 0
                      + m
                      - poss VU.! (k-1)
                 else poss VU.! i
                      - poss VU.! (i-1)

  -- 合計: Σ_i gap[i] * (ws[j]-ws[i])
  let total =
        VU.ifoldl' (\acc i g ->
          let j  = cs VU.! i
              xi = ws VU.! j - ws VU.! i
          in acc + g * xi) 0 gaps

  print total
