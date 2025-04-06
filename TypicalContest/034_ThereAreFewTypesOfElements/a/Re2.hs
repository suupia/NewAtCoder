{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.IntMap.Strict qualified as M  -- Set → Map へ
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, k] <- getInts
  as <- getInts
  -- UArray に変換 (0-based index)
  let arr = listArray (0, n-1) as :: UArray Int Int
  print $ solve n k arr

----------------------------------------------------------------
-- 2 ポインタ法で「種類数が K 以下の連続区間」のうち最大長を返す
----------------------------------------------------------------
solve :: Int -> Int -> UArray Int Int -> Int
solve n k arr = go 0 0 M.empty 0
  where
    go :: Int -> Int -> M.IntMap Int -> Int -> Int
    go left right freq ans
      | right == n = ans  -- 右端が末尾に到達したら終わり
      | otherwise =
          let x = arr ! right
              cnt = M.findWithDefault 0 x freq
              freq' = M.insert x (cnt + 1) freq
          in
            if M.size freq' <= k
               then
                 -- 種類数が K 以下なら区間を伸ばして次へ
                 let newAns = max ans (right - left + 1)
                 in go left (right + 1) freq' newAns
               else
                 -- 種類数が K を超えたので shrink で左端を動かす
                 let (left', freq'') = shrink left freq'
                 in go left' right freq'' ans

    ----------------------------------------------------------------
    -- shrink left freq
    --   今の freq が種類数 K を超えているので、
    --   左端の要素を 1 つずつ削って種類数 K 以下になるまで進める
    --   その後で (新しい left, 新しい freq) を返す
    ----------------------------------------------------------------
    shrink :: Int -> M.IntMap Int -> (Int, M.IntMap Int)
    shrink !lf !mp
      | M.size mp <= k = (lf, mp)
      | otherwise =
          let x = arr ! lf
              c = mp M.! x
              mp' = if c == 1
                      then M.delete x mp
                      else M.insert x (c-1) mp
          in shrink (lf+1) mp'
