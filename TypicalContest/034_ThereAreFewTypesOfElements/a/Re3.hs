import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List
import qualified Data.Map.Strict as M

readInts :: IO [Int]
readInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n,k] <- readInts
  as    <- readInts
  print $ f as as M.empty k 0 0

----------------------------------------------------------------
-- f (left : lefts) (right : rights) freq k curLen bestLen
--
--   lefts, rights: 「左端を進めるリスト」「右端を進めるリスト」
--   freq:          Map (要素 -> 出現回数)
--   k:             種類数の上限
--   curLen:        現在の区間長
--   bestLen:       これまでの最大区間長
--
-- ロジック：
--   - まず freq の種類数を判定
--   - 種類数が k 以下であれば、「右端を伸ばす処理」を行う
--   - 種類数が k より大きいなら、「左端を縮める処理」を行う
--
--  最終的に最大区間長 bestLen を返す
----------------------------------------------------------------

f :: [Int]           -- ^ これから「追加（右端を伸ばす）」する要素たち
  -> [Int]           -- ^ これから「削除（左端を詰める）」する要素たち
  -> M.Map Int Int   -- ^ 出現回数 (要素 -> 個数)
  -> Int             -- ^ k (種類数の上限)
  -> Int             -- ^ 今の区間長 curLen
  -> Int             -- ^ これまでの最大区間長 bestLen
  -> Int             -- ^ 結果：最大区間長
--------------------------------------------------

f [] _ _ _ _ bestLen = bestLen

f (x:xs) [] freq k curLen bestLen =
  let freq'   = insertFreq freq x
      newLen  = curLen + 1
      newBest = if M.size freq' <= k
                then max bestLen newLen
                else bestLen
  in f xs [] freq' k newLen newBest

f (x:xs) (y:ys) freq k curLen bestLen
  | M.size freq <= k =
      let freq'   = insertFreq freq x
          newLen  = curLen + 1
          newBest = if M.size freq' <= k
                    then max bestLen newLen
                    else bestLen
      in f xs (y:ys) freq' k newLen newBest
  | otherwise =
      let freq'   = deleteFreq freq y
          newLen  = curLen - 1
      in f (x:xs) ys freq' k newLen bestLen

insertFreq :: M.Map Int Int -> Int -> M.Map Int Int
insertFreq freq x =
  let oldCount = M.findWithDefault 0 x freq
  in M.insert x (oldCount + 1) freq

deleteFreq :: M.Map Int Int -> Int -> M.Map Int Int
deleteFreq freq x =
  case M.lookup x freq of
    Just c  | c > 1 -> M.insert x (c - 1) freq
            | c == 1 -> M.delete x freq
    _ -> freq  -- 存在しない or 0 なら何もしない
