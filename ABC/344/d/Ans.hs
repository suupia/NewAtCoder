{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

import Control.Monad
import Data.Maybe (fromJust)
import Data.Vector qualified as V

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

readIntBS :: BS.ByteString -> Int
readIntBS = fst . fromJust . BS.readInt

-- T の j..j+sl-1 が s と一致するか？
matches :: BS.ByteString -> Int -> BS.ByteString -> Bool
matches t j s =
  let sl = BS.length s
  in BS.take sl (BS.drop j t) == s

-- 1 袋分（bag 内の全ての文字列）で dp を更新
stepBag :: BS.ByteString -> V.Vector Int -> [BS.ByteString] -> V.Vector Int
stepBag t dp bag =
  -- 「使わない」遷移は dp をそのまま残す
  -- 「使う」遷移は各 s について更新候補を集めて accum min
  foldl' applyOne dp bag
  where
    tl = BS.length t
    inf = 10^9 :: Int
    applyOne :: V.Vector Int -> BS.ByteString -> V.Vector Int
    applyOne cur s =
      let sl = BS.length s
          ups =
            [ (j + sl, V.unsafeIndex cur j + 1)
            | j <- [0 .. tl - sl]
            , V.unsafeIndex cur j < inf
            , matches t j s
            ]
      in V.accum min cur ups

-- 残りトークン列から N 袋ぶん取り出す
-- 形式: m s1 s2 ... sm | m s1 ... sm | ...
parseBags :: Int -> [BS.ByteString] -> ([[BS.ByteString]], [BS.ByteString])
parseBags = go []
  where
    go acc 0 toks = (reverse acc, toks)
    go acc k (mTok:rest) =
      let m = readIntBS mTok
          (ss, rest') = splitAt m rest
      in go (ss:acc) (k-1) rest'
    go _ _ [] = error "unexpected EOF while parsing bags"

main :: IO ()
main = do
  -- 入力: 1 行目 T
  t <- BS.getLine
  -- 以降をトークン化
  toks <- BS.words <$> BS.getContents
  let n = readIntBS (head toks)
      toks' = tail toks
      (bags, rest) = parseBags n toks'
      !_ = dbg (BS.unpack t, n, map (map BS.unpack) bags, length rest)

  let tl  = BS.length t
      inf = 10^9 :: Int
      dp0 = V.generate (tl + 1) (\i -> if i == 0 then 0 else inf)
      dpF = foldl' (stepBag t) dp0 bags
      ans = dpF V.! tl
      out = if ans >= inf `div` 2 then (-1) else ans

  print out
