module Lib.Grid where

import qualified Data.Array.IArray  as A
import           Data.Array.ST      hiding (modifyArray)
import           Data.Array.Unboxed (UArray)
import           Data.Foldable
import           Data.Ix            (Ix, range)

-- |
-- GHC 9.4.5 環境向けに自作した配列要素更新関数。
-- modifyArray の代わりに使用する。
modifyArray ::
  (MArray a e m, Ix i, Monad m) =>
  -- | 可変配列
  a i e ->
  -- | インデックス
  i ->
  -- | 値を更新する関数
  (e -> e) ->
  -- | 戻り値（副作用）
  m ()
modifyArray arr idx updateFn = do
  -- 1. 現在の要素の値を読み込む (readArray)
  currentValue <- readArray arr idx

  -- 2. 更新関数を適用して新しい値を計算
  let newValue = updateFn currentValue

  -- 3. 新しい値を配列に書き込む (writeArray)
  writeArray arr idx newValue

-- 反時計回り に90度回転
rotateGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> UArray (Int, Int) e
rotateGrid grid =
  A.listArray
    newBnds
    [ grid A.! newIndex i j
      | i <- [rMin' .. rMax'],
        j <- [cMin' .. cMax']
    ]
  where
    -- 元の配列の境界
    ((rMin, cMin), (rMax, cMax)) = A.bounds grid

    -- 回転後の新しい配列の境界
    -- (r, c) -> (c, r) になるため、rとcの範囲が入れ替わる
    newBnds@((rMin', cMin'), (rMax', cMax')) = ((cMin, rMin), (cMax, rMax))

    -- (i', j') は回転後の座標
    -- (i, j) は元の座標
    -- 元の座標 (i, j) = newIndex (i', j')
    -- 反時計回り (CCW): (i', j') の要素は、元の配列の (rMax - j' + rMin, i') の値
    newIndex :: Int -> Int -> (Int, Int)
    newIndex i' j' = (rMax + rMin - j', i')

shiftGrid :: (A.IArray UArray e) => UArray (Int, Int) e -> (Int, Int) -> UArray (Int, Int) e
shiftGrid grid (s, t) =
  A.listArray bnds [grid A.! (loop rMin rMax i s, loop cMin cMax j t) | i <- [rMin .. rMax], j <- [cMin .. cMax]]
  where
    bnds@((rMin, cMin), (rMax, cMax)) = A.bounds grid
    loop low high curr shift =
      let len = high - low + 1
          offset = curr - low
       in low + ((offset + shift) `mod` len)

-- グリッドの配列から二次元累積和を構築する (速度を稼ぐため MArray を利用)
-- ((1,1), (h, w)) -> ((1, 1), (h + 1, w + 1)) になる (+1 は scanl の 0 が追加される)
prefixSumGridArray :: UArray (Int, Int) Int -> UArray (Int, Int) Int
prefixSumGridArray as = runSTUArray $ do
  s <- newArray b (0 :: Int)

  -- 元の値を s の対応する (i+1, j+1) にコピー
  for_ (range (A.bounds as)) $ \(i, j) -> do
    writeArray s (i + 1, j + 1) (as A.! (i, j))

  -- 行方向の累積和 (i=lh..uh+1, j=lw..uw)
  for_ [(i, j) | i <- [lh .. uh + 1], j <- [lw .. uw]] $ \(i, j) -> do
    x <- readArray s (i, j)
    modifyArray s (i, j + 1) (+ x)

  -- 列方向の累積和 (j=lw..uw+1, i=lh..uh)
  for_ [(i, j) | j <- [lw .. uw + 1], i <- [lh .. uh]] $ \(i, j) -> do
    x <- readArray s (i, j)
    modifyArray s (i + 1, j) (+ x)

  return s
  where
    ((lh, lw), (uh, uw)) = A.bounds as
    b = ((lh, lw), (uh + 1, uw + 1))

rectRangeSum :: UArray (Int, Int) Int -> (Int, Int) -> (Int, Int) -> Int
rectRangeSum s (a, b) (c, d) = s A.! (c, d) - s A.! (a, d) - s A.! (c, b) + s A.! (a, b)
