{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- マッチ判定
match :: String -> String -> Bool
match t t'
  | t == t' = True
  | n == m && (length . filter not $ zipWith (==) t t') == 1 = True
  | n - m == 1 && i + j >= m = True -- 削除
  | m - n == 1 && i + j >= n = True -- 挿入
  | otherwise = False
  where
    n = length t
    m = length t'
    xs = zipWith (==) t t'
    xs' = zipWith (==) (reverse t) (reverse t')
    i = length (takeWhile id xs)
    j = length (takeWhile id xs')
    !_ = dbg ("(n, m, i, j)", n, m, i, j)

-- インデックス付き
indexed :: Int -> [a] -> [(Int, a)]
indexed start = zip [start..]

-- 改行付き出力
printList :: Show a => [a] -> IO ()
printList = putStrLn . unwords . map show

-- 入力
main :: IO ()
main = do
  [nStr, t'] <- words <$> getLine
  let n = read nStr
  ss <- replicateM n getLine
  let ss' = filter (\(_, t) -> match t t') (indexed 1 ss)
  print $ length ss'
  printList $ map fst ss'
