{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as M  -- Set → Map へ

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

shakutori :: (b -> a -> Bool)       -- 条件 p
          -> (b -> a -> b)         -- 右端を伸ばす演算
          -> (b -> a -> b)         -- 左端を縮める演算
          -> b                     -- 初期値
          -> [a]                   -- 入力リスト
          -> [Int]                 -- 結果
shakutori p op invOp identity as = go as as 0 identity
  where
    go lls@(l:ls) [] len res = len : go ls [] (len - 1) (invOp res l)
    go lls@(l:ls) rrs@(r:rs) len res
      | p res r  = go lls rs (len + 1) (op res r)
      | len == 0 = 0 : go ls rs 0 identity
      | otherwise = len : go ls rrs (len - 1) (invOp res l)
    go _ _ _ _ = []

main :: IO ()
main = do
  [n, k] <- getInts
  as <- getInts
  let ans = shakutori
              (\mp x -> let cnt = M.findWithDefault 0 x mp
                            newKind = if cnt == 0 then M.size mp + 1 else M.size mp
                        in newKind <= k)
              (\mp x -> M.insertWith (+) x 1 mp) -- カウントを1増やす
              (\mp x -> let cnt = M.findWithDefault 0 x mp
                        in if cnt == 1 then M.delete x mp else M.insert x (cnt - 1) mp)
              M.empty
              as
  print $ maximum ans  -- 最長の長さだけ出力
