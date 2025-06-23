{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import           Data.Char               (isSpace)
import           Data.List               (sort, unfoldr, foldl')
import qualified Data.Vector.Unboxed     as U
import           Data.Int                (Int64)
import           Debug.Trace             (traceShow)

-- ---------- 入力ユーティリティ ----------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- ---------- lower_bound (B_j < x の個数) ----------
lowerBound :: U.Vector Int -> Int -> Int
lowerBound v x = go 0 (U.length v)
  where
    go l r
      | l >= r    = l
      | otherwise =
          let mid = (l + r) `div` 2
          in if U.unsafeIndex v mid < x
                then go (mid + 1) r
                else go l mid

-- ---------- main ----------
main :: IO ()
main = do
    [n, m, p] <- getInts
    as <- getInts
    bs <- getInts

    -- B を昇順ソートし，ベクタ化
    let vecB  = U.fromList . sort $ bs           -- 長さ m
        preS  = U.scanl' (\acc b -> acc + fromIntegral b) 0 vecB  -- 長さ m+1 (Int64)
        p64   = fromIntegral p   :: Int64
        mInt  = m

        totalFor :: Int -> Int64
        totalFor ai =
          let k   = lowerBound vecB (p - ai)           -- Int
              ai64 = fromIntegral ai                   -- Int64
              k64  = fromIntegral k
          in  ai64 * k64                               -- Σ (Aᵢ)
            +  preS U.! k                              -- Σ Bⱼ
            +  p64 * fromIntegral (mInt - k)           -- P 部分

        ans :: Int64
        ans = foldl' (\acc ai -> acc + totalFor ai) 0 as

    print ans
