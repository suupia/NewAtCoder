import Data.Array.ST
import Control.Monad
import Control.Monad.ST

solve :: Int -> [Int] -> [Int]
solve n a = runST $ do
    -- 差分配列 D, 累積和配列 C, 配列 A の初期化
    c <- newArray (0, n - 1) 0 :: ST s (STUArray s Int Int)
    d <- newArray (0, n) 0 :: ST s (STUArray s Int Int)
    asm <- newListArray (0, n - 1) a :: ST s (STUArray s Int Int)

    forM_ [0..n-1] $ \i -> do
        -- 差分を累積し、C[i] を更新
        when (i > 0) $ do
            ciPrev <- readArray c (i - 1)
            di <- readArray d i
            writeArray c i (ciPrev + di)

        -- 配列 A を更新
        ci <- readArray c i
        ai <- readArray asm i
        writeArray asm i (ai + ci)

        -- 現在の石の個数を取得し、差分 D を更新
        aiUpdated <- readArray asm i
        let cnt = min aiUpdated (n - i - 1)
        modifyArray asm i (subtract cnt)
        when (cnt > 0) $ do
            modifyArray d (i + 1) (+1)
            when (i + cnt + 1 <= n) $
                modifyArray d (i + cnt + 1) (subtract 1)

    -- 結果を計算
    forM [0..n-1] $ \i -> readArray asm i
  where
    -- 配列の値を更新する関数
    modifyArray arr i f = do
        x <- readArray arr i
        writeArray arr i (f x)

main :: IO ()
main = do
    n <- readLn
    a <- map read . words <$> getLine
    putStrLn $ unwords $ map show $ solve n a

