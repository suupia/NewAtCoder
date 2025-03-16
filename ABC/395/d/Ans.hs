{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char (isSpace)
import Data.List (unfoldr)
import Data.Maybe (fromJust)
import Data.Array.IO

-- 高速入力
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, q] <- getInts
  
  -- A[ℓ] = 論理巣ℓが対応する「実際の巣」番号
  -- B[a] = 実際の巣aを表す「論理巣」番号
  -- nestOf[p] = 鳩pが現在属する「論理巣」番号
  a      <- newArray (1, n) 0 :: IO (IOUArray Int Int)
  b      <- newArray (1, n) 0 :: IO (IOUArray Int Int)
  nestOf <- newArray (1, n) 0 :: IO (IOUArray Int Int)
  
  -- 初期化: 論理巣 i と 実際の巣 i が 1対1 で対応
  forM_ [1..n] $ \i -> do
    writeArray a i i  -- 論理巣 i は 実際の巣 i
    writeArray b i i  -- 実際の巣 i は 論理巣 i
    writeArray nestOf i i  -- 鳩 i は 論理巣 i に属する
  
  replicateM_ q $ do
    op <- getInts
    case op of
      --------------------------------------------------
      -- 種類1: 1 aP bN
      --   鳩 aP を今いる巣から取り出し、巣 bN へ移動
      [1, aP, bN] -> do
        -- 実際の巣 bN に対応する論理巣を取り出し
        lnB <- readArray b bN
        -- 鳩 aP の論理巣を  lnB に更新
        writeArray nestOf aP lnB
      
      --------------------------------------------------
      -- 種類2: 2 aN bN
      --   巣 aN にいる鳩 と 巣 bN にいる鳩 を一斉に swap
      [2, aN, bN] -> do
        -- 実際の巣 aN/bN が、どの論理巣かをそれぞれ取得
        lnA <- readArray b aN
        lnB <- readArray b bN
        -- 今、論理巣 lnA が表す実際の巣 = A[lnA]
        -- 今、論理巣 lnB が表す実際の巣 = A[lnB]
        
        -- A[lnA] と A[lnB] を swap (実際の巣番号を交換)
        aA <- readArray a lnA
        aB <- readArray a lnB
        writeArray a lnA aB
        writeArray a lnB aA
        
        -- B[aN] と B[bN] を swap (実際の巣 -> 論理巣番号 の対応を交換)
        writeArray b aN lnB
        writeArray b bN lnA
      
      --------------------------------------------------
      -- 種類3: 3 aP
      --   鳩 aP のいる実際の巣を出力
      [3, aP] -> do
        ln <- readArray nestOf aP  -- 鳩 aP の論理巣
        actualN <- readArray a ln  -- その論理巣が表す実際の巣
        print actualN
      
      _ -> return ()
