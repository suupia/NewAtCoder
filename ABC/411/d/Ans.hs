{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)


getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, qCount] <- getInts
  qs <- replicateM qCount getLine
  -- クエリをパースしつつ、文字列は逆に保存する
  res <-
    foldM
      ( \acc q -> do
          case head q of
            '1' -> do
              let [_, p] = map read $ words q :: [Int]
              return ((1, p, "") : acc)
            '2' -> do
              let (_ : pStr : wRest) = words q
                  p = read pStr :: Int
                  w = unwords wRest -- ← ここがポイント！
              return ((2, p, w) : acc)
            '3' -> do
              let [_, p] = map read $ words q :: [Int]
              return ((3, p, "") : acc)
            _ -> return acc
      )
      ([] :: [(Int, Int, String)])
      qs

  let qs' = reverse res
  let !_ = dbg qs'

  -- | サーバー文字列を復元するための逆走関数
  --   go qs i acc
  --   - qs: 逆順に処理するクエリのリスト
  --   - i:  現在のサーバーが「どの PC の文字列に依存しているか」（0 なら直接構築状態）
  --   - acc: 現時点で構築中のサーバー文字列
  let go [] i acc = acc  -- クエリをすべて処理し終えたら acc が答え
      go ((cmd, p, w) : rest) i acc =
        case cmd of
          1 -> 
            -- クエリ: 1 p
            -- 「サーバー文字列を PC p にコピーする」
            -- → サーバー側には直接影響しないが、
            --    サーバーが PC p に依存していた場合、依存が切れる（コピーで断絶）
            if i == p 
              then go rest 0 acc  -- 依存を断ち、自前構築モードへ
              else go rest i acc  -- 依存なし。状態変化なし。

          2 -> 
            -- クエリ: 2 p s
            -- 「PC p に s を末尾追加」
            -- → サーバーが PC p に依存していれば、その追加分も含める
            if i == p 
              then go rest i (w ++ acc)  -- 追加分を先頭に付ける
              else go rest i acc  -- 関係ない PC なので無視

          3 -> 
            -- クエリ: 3 p
            -- 「サーバーを PC p の文字列に置き換え」
            -- → 依存先を PC p に切り替える
            if i == 0 
              then go rest p acc  -- 構築モードから依存モードへ切り替え
              else go rest i acc  -- すでに依存モードならそのまま

          _ -> 
            -- 念のためその他のケースは無視（出ない）
            go rest i acc
  let ans = go (reverse qs') 0 ""
  BS.putStrLn $ BS.pack ans
