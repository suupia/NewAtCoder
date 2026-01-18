import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Bits ((.&.))
import qualified Data.ByteString.Char8 as B
import qualified Data.Vector.Unboxed.Mutable as MV

data FenwickTree s = FenwickTree { 
    size :: Int, 
    tree :: MV.MVector s Int 
}

newFenwickTree :: Int -> ST s (FenwickTree s)
newFenwickTree n = FenwickTree n <$> MV.replicate (n + 1) 0

-- 0-indexed で受け取り、内部で 1-indexed に変換
addFT :: FenwickTree s -> Int -> Int -> ST s ()
addFT (FenwickTree n v) idx val = go (idx + 1)
  where
    go i | i > n     = return ()
         | otherwise = MV.modify v (+ val) i >> go (i + (i .&. (-i)))

-- [l, r) の和
sumFT :: FenwickTree s -> Int -> Int -> ST s Int
sumFT ft l r = (-) <$> prefixSum ft r <*> prefixSum ft l
  where
    -- [0, i) の和を取得
    prefixSum (FenwickTree _ v) i = go i 0
      where
        go 0 acc = return acc
        go j acc = do
            val <- MV.read v j
            go (j - (j .&. (-j))) (acc + val)

solve :: Int -> B.ByteString -> Int
solve n s = runST $ do
    -- D_i の範囲は -N ～ N。
    -- 0-indexed にするため、最小値 -N を 0 にオフセットする (+N)。
    -- インデックス範囲は 0 ～ 2N
    let offset = n
    fw <- newFenwickTree (2 * n + 1)
    
    -- D_0 = 0 を登録 (offset を足して n 番目に add)
    addFT fw offset 1
    
    let -- ByteString を直接 unpack せずに処理して高速化
        loop str currentD ans = case B.uncons str of
            Nothing -> return ans
            Just (c, cs) -> do
                let nextD = case c of
                        'A' -> currentD + 1
                        'B' -> currentD - 1
                        _   -> currentD
                
                -- ACL 風: sum(0, nextD + offset) で [0, nextD + offset) の和を取得
                -- つまり index < nextD + offset となる要素の個数
                cnt <- sumFT fw 0 (nextD + offset)
                
                -- 現在の値を登録
                addFT fw (nextD + offset) 1
                loop cs nextD (ans + cnt)
                
    loop s 0 0

main :: IO ()
main = do
    line1 <- B.getLine
    let n = maybe 0 fst (B.readInt line1)
    s <- B.getLine -- 文字列 S
    print $ solve n s
