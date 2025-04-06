{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as M  -- Set → Map へ
import Data.Array.Unboxed

-- 入力をスペース区切りの Int のリストとして読む
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine


main :: IO ()
main = do
  [n, k] <- getInts
  asList <- getInts
  -- UArray に詰める (0-based index)
  let arr = listArray (0, n-1) asList :: UArray Int Int
  print $ solve n k arr

----------------------------------------------------------------
-- 2 ポインタ法で「種類数が K 以下の連続区間」のうち最長を返す
----------------------------------------------------------------
solve :: Int -> Int -> UArray Int Int -> Int
solve n k arr = go 0 0 M.empty 0
  where
    -- go left right freq ans
    --   left, right: 現在の区間 [left, right)（右端は開区間）
    --   freq:        種類数管理 (要素 → 出現回数)
    --   ans:         これまでに得られた最長長さ
    go :: Int -> Int -> M.IntMap Int -> Int -> Int
    go left right freq ans
      -- 右端が末尾まで到達したら、今までの最大長 ans を返す
      | right == n = ans
      | otherwise =
          -- 右端の要素 x を 1 つ追加してみる
          let x = arr ! right
              c = M.findWithDefault 0 x freq
              freq' = M.insert x (c+1) freq
          in
            if M.size freq' <= k
               then
                 -- 種類数が K 以下なら、区間を [left, right+1) に広げて次へ
                 -- 長さは (right+1 - left)
                 let newLen = (right + 1) - left
                     newAns = max ans newLen
                 in go left (right+1) freq' newAns
               else
                 -- 種類数が K を超えた場合は、左端を動かして種類数を減らす
                 shrink left right freq' ans

    -- shrink: 左端を右に動かして、種類数が K 以下になるまで縮める
    shrink :: Int -> Int -> M.IntMap Int -> Int -> Int
    shrink left right freq ans
      | M.size freq <= k = go left right freq ans  -- K 以下になったら再び go へ
      | otherwise =
          let x = arr ! left
              c = freq M.! x
              freq' = if c == 1
                        then M.delete x freq
                        else M.insert x (c-1) freq
          in shrink (left+1) right freq' ans
