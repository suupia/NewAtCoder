import Control.Monad
import Data.Array.Unboxed
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import qualified Data.Map.Strict as M

-- 入力読み取り
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- イミュータブル UArray 上で純粋に二分探索する lowerBound
-- 「arr 内で x 以上が初めて現れる位置」を返す
lowerBound :: Int -> UArray Int Int -> Int
lowerBound x arr = go 0 (snd (bounds arr))
  where
    go l r
      | l >= r    = l
      | otherwise =
          let mid = (l + r) `div` 2
              xm  = arr ! mid
          in if xm >= x
             then go l mid
             else go (mid + 1) r

-- イチゴ (p, q) を切り分け後のピース ID (xIndex, yIndex) に変換
getId :: UArray Int Int -> UArray Int Int -> (Int, Int) -> (Int, Int)
getId as bs (p, q) = (lowerBound p as, lowerBound q bs)

main :: IO ()
main = do
  [w, h] <- getInts
  [n] <- getInts
  pqs <- replicateM n $ do
    [p, q] <- getInts
    pure (p, q)

  [a] <- getInts
  as <- listArray (0, a) . (++ [w]) <$> getInts  -- a_{A+1} = W を追加

  [b] <- getInts
  bs <- listArray (0, b) . (++ [h]) <$> getInts  -- b_{B+1} = H を追加

  -- 各イチゴがどのピースに属するかを求める
  let ids = map (getId as bs) pqs

  -- ピースごとにイチゴ数を数える
  let pieceMap = foldl' (\acc k -> M.insertWith (+) k 1 acc) M.empty ids

  let numPiecesWithStrawberries = M.size pieceMap
      totalPieces               = (snd (bounds as) + 1) * (snd (bounds bs) + 1)

  -- (A+1)*(B+1) 全ピース中、イチゴが乗っているピースが足りなければ最小は0
  let minStrawberries
        = if numPiecesWithStrawberries < totalPieces
            then 0
            else minimum (M.elems pieceMap)

  let maxStrawberries = maximum (M.elems pieceMap)

  -- 結果出力
  putStrLn $ unwords [show minStrawberries, show maxStrawberries]
