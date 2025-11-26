{-# LANGUAGE BangPatterns #-}

import           Control.Monad
import           Data.Bits
import qualified Data.ByteString.Char8 as BS
import           Data.List             (foldl')
import           Data.Maybe

-- {{{ IO Helpers
getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

-- }}}

main :: IO ()
main = do
  -- 1. 入力
  [n, m] <- getInts
  uvs <- replicateM m $ do
    [u, v] <- getInts
    return (u - 1, v - 1) -- 0-based index

  -- 2. 再帰的なDFSによる全探索
  -- dfs k mask
  --   k    : 現在着目している頂点のインデックス (0 〜 n-1)
  --   mask : 現在の塗り分け状況（ビットマスクで管理。iビット目が0なら色A、1なら色B）
  let dfs :: Int -> Int -> Int
      dfs k mask
        | k == n =
            -- ベースケース: 全ての頂点の色を決め終わった
            -- この塗り方で矛盾する（両端が同色の）辺の数を数えて返す
            countBadEdges mask uvs
        | otherwise =
            -- 再帰ステップ:
            -- 頂点 k を「色A(ビット0)にする場合」と「色B(ビット1)にする場合」の両方を試す
            let costA = dfs (k + 1) mask -- そのまま (kビット目は0)
                costB = dfs (k + 1) (setBit mask k) -- kビット目を1にする
             in min costA costB -- 小さい方を採用

      -- 矛盾する辺を数える関数
      countBadEdges mask =
        foldl'
          ( \acc (u, v) ->
              if testBit mask u == testBit mask v then acc + 1 else acc
          )
          0

  -- 3. 計算実行 (初期状態: 頂点0, マスク0)
  print $ dfs 0 0

  -- $$O(M \cdot 2^N)$$
  --
  -- 全探索の部分 ($2^N$):dfs 関数は、各頂点 k に対して「ビットを立てない場合（色A）」と「ビットを立てる場合（色B）」の2通りに分岐し、頂点数 $N$ の深さまで再帰します。メモ化などは行われていないため、葉（ベースケース k == n）に到達する回数は $2^N$ 回になります。
  -- 判定の部分 ($M$):ベースケース（k == n）に到達するたびに、countBadEdges 関数が呼ばれます。この関数は、与えられた $M$ 本の辺すべてについて「両端の色が同じか」を確認するため、1回あたり $O(M)$ の時間がかかります。
  -- これらを合わせると、全体の計算量は $O(M \cdot 2^N)$ となります。
