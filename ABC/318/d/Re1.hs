{-# LANGUAGE BangPatterns #-}
import qualified Data.ByteString.Char8 as BS
import           Data.Char      (isSpace)
import           Data.Bits
import           Data.Int       (Int64)
import           Data.List      (unfoldr)
import qualified Data.Vector.Unboxed         as U
import qualified Data.Vector.Unboxed.Mutable as UM
import           Control.Monad  (forM_, zipWithM_)
import           System.IO      (stdout, hFlush)

-- ---------- 入力ユーティリティ ----------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine
-- ----------------------------------------

main :: IO ()
main = do
  [n] <- getInts
  let size = n * n                           -- 行列を 1 次元で保持
  matM <- UM.replicate size (0 :: Int64)

  -- 辺情報を読み取り、対称行列へ格納
  forM_ [0 .. n - 2] $ \i -> do
    row <- getInts                           -- 長さ n-i-1 行
    zipWithM_ (\j w -> do
                 let !w' = fromIntegral w
                     p  = i*n + j
                     q  = j*n + i
                 UM.unsafeWrite matM p w'
                 UM.unsafeWrite matM q w')
              [i+1 .. n-1] row

  mat <- U.unsafeFreeze matM                -- 不変化

  -- 辺重み参照関数
  let weight !a !b = mat U.! (a*n + b)

      fullMask = (1 `shiftL` n) - 1 :: Int

      -- 未使用頂点を bitmask で持つ DFS
      dfs :: Int -> Int64
      dfs !used
        | used == fullMask = 0
        | otherwise        =
            let v = firstUnused 0
                firstUnused !k
                  | testBit used k = firstUnused (k+1)
                  | otherwise      = k
                usedV = setBit used v
                try w best
                  | w == n        = best
                  | testBit used w = try (w+1) best
                  | otherwise =
                      let !cand = weight v w + dfs (setBit usedV w)
                      in  try (w+1) (max best cand)
            in  try (v+1) 0

      -- --- 偶奇で場合分け (奇数なら 1 頂点だけ捨てる) ---
      answer
        | even n   = dfs 0
        | otherwise =
            maximum [ dfs (bit v) | v <- [0 .. n-1] ]

  print answer
  hFlush stdout
