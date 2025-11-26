import Control.Monad
import Data.Bits
import qualified Data.ByteString.Char8 as BS
import Data.Maybe

-- IO Helper: 行を読み込んで整数のリストにする
getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

main :: IO ()
main = do
  -- 1. 入力の読み込み
  [n, m] <- getInts
  
  -- 辺のリストを読み込み (0-based index に変換)
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u - 1, v - 1)

  -- 2. bit全探索
  -- 2^N 通りの塗り分け方を全て試す
  -- mask の i ビット目が 0 ならグループA、1 ならグループB とする
  
  let solve mask = countBadEdges mask uvs
  
      -- その塗り分け方で、削除が必要な辺（両端が同じ色の辺）を数える
      countBadEdges mask edges = length $ filter (isBad mask) edges
      
      -- 両端の頂点のビット（色）が同じなら Bad
      isBad mask (u, v) = testBit mask u == testBit mask v
  
  -- 3. 全パターン [0 .. 2^N - 1] の中で、削除数が最小になるものを探す
  -- N <= 10 なので 2^10 = 1024 通り程度。一瞬で終わります。
  let ans = minimum [ solve mask | mask <- [0 :: Int .. (2^n) - 1] ]
  
  print ans
