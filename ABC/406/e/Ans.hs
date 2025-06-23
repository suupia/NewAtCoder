{-# LANGUAGE BangPatterns #-}
import Control.Monad
import Control.Monad.ST       (runST, ST)
import Data.Bits              (testBit, shiftL)
import Data.Char              (isSpace)
import Data.List              (unfoldr)
import qualified Data.ByteString.Char8 as BS
import qualified Data.Vector.Mutable   as MV

modulo :: Integer
modulo = 998244353

-- -------- 入出力ユーティリティ --------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- ---------- 本質部分：桁 DP ----------
solve :: Integer -> Int -> Integer
solve n k = runST $ do
    -- 可変ベクタ：cntLt / sumLt / cntEq / sumEq   (長さ k+2 で十分)
    cntLt <- MV.replicate (k+2) (0 :: Integer)
    sumLt <- MV.replicate (k+2) (0 :: Integer)
    cntEq <- MV.replicate (k+2) (0 :: Integer)
    sumEq <- MV.replicate (k+2) (0 :: Integer)
    MV.write cntEq 0 1                       -- 現在まだ N と一致、popcount=0、値=0

    -- 59 から 0 まで各ビットを処理
    let step :: Int -> ST s ()
        step (-1) = return ()                -- 全ビット処理終了
        step i = do
          -- 次の配列（全て 0 初期化）
          cntLt' <- MV.replicate (k+2) 0
          sumLt' <- MV.replicate (k+2) 0
          cntEq' <- MV.replicate (k+2) 0
          sumEq' <- MV.replicate (k+2) 0

          let bitVal = (1 `shiftL` i) `mod` modulo
              nBit   = if testBit n i then 1 else 0     -- N の i ビット目(0/1)

              -- 便利関数：vec[idx] += val (mod)
              add v idx val = when (val /= 0) $ do
                                old <- MV.read v idx
                                MV.write v idx $! (old + val) `rem` modulo

          -- popcount 0 .. k でループ
          forM_ [0 .. k] $ \pop -> do
            -- -------- 既に N より小さい集合 (cntLt, sumLt) ------------
            clt <- MV.read cntLt pop
            slt <- MV.read sumLt pop
            when (clt /= 0) $ do
              -- ビット 0 を置く
              add cntLt' pop       clt
              add sumLt' pop       slt
              -- ビット 1 を置く
              when (pop + 1 <= k) $ do
                add cntLt' (pop+1)  clt
                add sumLt' (pop+1) ((slt + clt * bitVal) `rem` modulo)

            -- -------- まだ N と一致集合 (cntEq, sumEq) ----------------
            ceq <- MV.read cntEq pop
            seqv<- MV.read sumEq pop
            when (ceq /= 0) $
              if nBit == 0
                then do
                  -- Nのビットが0: 置けるのは0のみで依然一致
                  add cntEq' pop   ceq
                  add sumEq' pop   seqv
                else do
                  -- (1) ビット1を置いてまだ一致
                  when (pop + 1 <= k) $ do
                    add cntEq' (pop+1)  ceq
                    add sumEq' (pop+1) ((seqv + ceq * bitVal) `rem` modulo)
                  -- (2) ビット0を置いて「より小さい」側へ
                  add cntLt' pop   ceq
                  add sumLt' pop   seqv

          -- カレント配列 ← 次配列
          forM_ [0 .. k] $ \idx -> do
            MV.read cntLt' idx >>= MV.write cntLt idx
            MV.read sumLt' idx >>= MV.write sumLt idx
            MV.read cntEq' idx >>= MV.write cntEq idx
            MV.read sumEq' idx >>= MV.write sumEq idx

          step (i - 1)

    step 59
    -- 結果は popcount==K の (Lt + Eq) の総和
    sLtK <- MV.read sumLt k
    sEqK <- MV.read sumEq k
    pure $ (sLtK + sEqK) `rem` modulo

-- ------------ メイン ------------
main :: IO ()
main = do
  [t] <- getInts
  replicateM_ t $ do
    [n, k] <- getInts
    print $ solve (fromIntegral n) k
