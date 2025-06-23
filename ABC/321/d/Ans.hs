{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import           Data.Char              (isSpace)
import           Data.List              (sort, unfoldr, foldl')
import           Data.Array.IArray
import           Data.Int               (Int64)
import           Debug.Trace            (traceShow)

-- ---------------- 入力 ----------------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt     . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- ---------- lower_bound: x 未満の要素数 ----------
lowerBound :: Integer -> Array Int Integer -> Int
lowerBound x arr = go 0 n
  where
    (_, hi) = bounds arr
    n       = hi + 1                 -- 要素数 = m
    go l r
      | l >= r    = l
      | arr ! mid < x = go (mid + 1) r
      | otherwise     = go l mid
      where mid = (l + r) `div` 2

-- ---------- main ----------
main :: IO ()
main = do
    _ : m : p : _ <- getInts        -- n は使わないので破棄
    as  <- getIntegers
    bs  <- getIntegers

    -- B を昇順にして Array 化（0 .. m-1）
    let mLen     = length bs
        bSortedL = sort bs
        bArr     = listArray (0, mLen - 1) bSortedL :: Array Int Integer

        -- 前からの累積和 Array（0 .. m）
        bSumArr  = listArray (0, mLen) $
                     scanl (+) 0 bSortedL :: Array Int Integer

        pI   = fromIntegral p  :: Integer
        mI   = fromIntegral mLen :: Integer

        -- 各 A_i について総価格を計算
        totalFor :: Integer -> Integer
        totalFor ai =
          let k   = lowerBound (pI - ai) bArr      -- Int
              kI  = fromIntegral k                 -- Integer
          in  ai * kI + bSumArr ! k + pI * (mI - kI)

        ans :: Integer
        ans = foldl' (\acc ai -> acc + totalFor ai) 0 as

    print ans
