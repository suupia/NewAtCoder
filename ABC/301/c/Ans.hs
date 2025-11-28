import Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS

main :: IO ()
main = do
  s <- BS.getLine
  t <- BS.getLine

  -- 1. '@' の数を数える
  let atS = BS.count '@' s
  let atT = BS.count '@' t

  -- 2. 'a'~'z' の出現回数を配列に記録する (O(N))
  -- '@' は除外して集計します
  let countChars str = accumArray (+) 0 ('a', 'z') 
                       [(c, 1) | c <- BS.unpack str, c /= '@'] :: UArray Char Int
      
  let cntS = countChars s
  let cntT = countChars t
  let atcoderChars = "atcoder"

  -- 3. 条件判定
  -- 条件A: 'atcoder' 以外の文字は、数が完全に一致していなければならない
  let checkNonAtcoder = all (\c -> cntS ! c == cntT ! c) 
                        [c | c <- ['a'..'z'], c `notElem` atcoderChars]

  -- 条件B: 'atcoder' の文字について、不足分を補うだけの '@' があるか
  -- (diff > 0 なら Sが多いので Tの'@'を消費、diff < 0 なら Tが多いので Sの'@'を消費)
  let diffs = [cntS ! c - cntT ! c | c <- atcoderChars]
  let neededInT = sum [d | d <- diffs, d > 0] -- T側で補うべき数
  let neededInS = sum [-d | d <- diffs, d < 0] -- S側で補うべき数

  let possible = checkNonAtcoder && (atS >= neededInS) && (atT >= neededInT)

  putStrLn $ if possible then "Yes" else "No"
