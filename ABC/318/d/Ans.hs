{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char                      (isSpace)
import Data.List                      (unfoldr)
import Debug.Trace                    (traceShow)
import Control.Monad
import Control.Monad.ST
import Data.Bits
import Data.Int                       (Int64)
import qualified Data.Vector.Unboxed         as U
import qualified Data.Vector.Unboxed.Mutable as UM

-- 1 行の整数を読む
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- i < j のとき (i,j) が何番目の入力かを計算
edgeIndex :: Int -> Int -> Int -> Int
edgeIndex n i j = i * (2 * n - i - 1) `div` 2 + (j - i - 1)

main :: IO ()
main = do
  [n] <- getInts
  let !_ = dbg n
  rest <- BS.getContents
  -- 残りをすべて読み取る（辺は N*(N-1)/2 本）
  let ws = map (fromIntegral :: Int -> Int64)
           $ unfoldr (BS.readInt . BS.dropWhile isSpace) rest
      m        = n * (n - 1) `div` 2
      edgesVec = U.fromListN m ws              -- 長さ m の重み表
      size     = 1 `shiftL` n                  -- 2^N
      -- 重みを取り出す関数
      weight :: Int -> Int -> Int64
      weight a b
        | a == b    = 0
        | otherwise = let (i,j) = if a < b then (a,b) else (b,a)
                       in edgesVec U.! edgeIndex n i j
      -- 未使用頂点で最小の番号を探す
      firstUnset :: Int -> Int -> Int
      firstUnset nmask b = go 0
        where
          go !k | k >= nmask       = nmask
                | testBit b k      = go (k + 1)
                | otherwise        = k

  -- ビット DP
  let answer :: Int64
      answer = runST $ do
        dp <- UM.replicate size (0 :: Int64)   -- dp[mask]
        forM_ [0 .. size - 1] $ \mask -> do
          val <- UM.unsafeRead dp mask
          let l = firstUnset n mask
          when (l < n) $                      -- ペアにされていない最小頂点 l
            forM_ [l + 1 .. n - 1] $ \i ->
              when (not $ testBit mask i) $ do
                let nmask = mask .|. bit l .|. bit i
                    v     = val + weight l i
                old <- UM.unsafeRead dp nmask
                when (v > old) $
                  UM.unsafeWrite dp nmask v
        UM.unsafeRead dp (size - 1)           -- 全頂点が処理済みの状態
  print answer
