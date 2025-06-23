{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import Data.Char          (isSpace)
import Data.List          (unfoldr)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Int           (Int64)
import Data.Array.IArray  (bounds)

-- --------- 入力ユーティリティ ---------
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- --------- 型エイリアス ---------
type Arr     = UArray Int Int  -- 値アクセス用配列
type Index   = Int
type Answer  = Int64           -- 積が最大 9e10 なので 64bit で安全

-- --------- 主要ロジック ---------
main :: IO ()
main = do
  [n] <- getInts
  ps  <- getInts
  let arr     = listArray (0, n - 1) ps :: Arr
      peaks   = findPeaks   n arr
      valleys = findValleys n arr
  print $ countTilde n peaks valleys

-- i-1 < i > i+1 を満たす位置 (Peak)
findPeaks :: Int -> Arr -> [Index]
findPeaks n a =
  [ i | i <- [1 .. n - 2]
      , a ! (i - 1) < a ! i
      , a ! i       > a ! (i + 1) ]

-- i-1 > i < i+1 を満たす位置 (Valley)
findValleys :: Int -> Arr -> [Index]
findValleys n a =
  [ i | i <- [1 .. n - 2]
      , a ! (i - 1) > a ! i
      , a ! i       < a ! (i + 1) ]

-- Peak / Valley 位置からチルダ型部分列の個数を数える
countTilde :: Int -> [Index] -> [Index] -> Answer
countTilde n peaks valleys =
    let up    = toArr (0 : peaks   ++ [n - 1])
        down  = toArr (0 : valleys ++ [n - 1])
        len   = snd (bounds up)     -- 添字上限 (同じ長さ)
        diff i j = fromIntegral (i - j) :: Answer

        -- パターン① Peak が Valley より後
        ans1 = sum [ diff (up ! i)       (down ! i)
                   * diff (up ! (i + 1)) (down ! (i + 1))
                   | i <- [1 .. len - 1] ]

        -- パターン② Peak が Valley より前
        ans2 = sum [ diff (up ! i)       (down ! (i - 1))
                   * diff (up ! (i + 1)) (down ! i)
                   | i <- [1 .. len - 1] ]
    in if up ! 1 > down ! 1 then ans1 else ans2
  where
    -- ★ 型を明示して曖昧さを排除 ★
    toArr :: [Int] -> UArray Int Int
    toArr xs = listArray (0, length xs - 1) xs
