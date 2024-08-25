import Control.Monad (forM_, when)
import Data.Array.MArray (newArray_, writeArray, readArray, MArray)
import Data.Array.IO (IOUArray)
import Data.Ix (Ix)

main :: IO ()
main = do
    s <- getLine 
    [n, m] <- map read . words <$> getLine
    let len = length s
    arr <- newArray_ (0, len - 1) :: IO (IOUArray Int Char)
    
    -- 文字列sを配列に格納
    forM_ [0..len-1] $ \i -> writeArray arr i (s !! i)
    
    -- n番目とm番目の文字を入れ替え（0-indexedにするために-1します）
    swapArray arr (n-1) (m-1)

    -- 結果の配列から新しい文字列を作成
    s' <- mapM (readArray arr) [0..len-1]
    putStrLn s'

-- 配列内の2つの要素を入れ替える関数
swapArray :: (MArray a e m, Ix i) => a i e -> i -> i -> m ()
swapArray as i j = do
  a <- readArray as i
  b <- readArray as j
  writeArray as j $! a
  writeArray as i $! b
{-# INLINE swapArray #-}