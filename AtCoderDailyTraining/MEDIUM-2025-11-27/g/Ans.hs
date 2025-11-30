{-# LANGUAGE CPP #-}

import           Control.Monad
import           Control.Monad.ST
import           Control.Monad.State
import qualified Data.Array.IArray            as A
import           Data.Array.Unboxed           (UArray)
import           Data.Array.ST
import           Data.Bool
import qualified Data.ByteString.Builder      as BSB
import qualified Data.ByteString.Char8        as BS
import qualified Data.ByteString.Lazy.Char8   as BSL
import           Data.Char
import           Data.Foldable
import           Data.Maybe
import qualified Data.List                    as L
import qualified Data.Vector.Unboxed          as VU

-- {{{ IO Helpers (テンプレート由来)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

-- }}}

main :: IO ()
main = do
  -- 入力の読み込み
  [n] <- getInts
  s <- getLine

  -- 差分リスト (Difference List) を使った解法
  -- type DList a = [a] -> [a]
  -- 関数合成 (.) を使うことで、リストの連結を O(1) で行い、全体で O(N) にします。
  let solve :: Int -> String -> ([Int] -> [Int])
      solve v [] = (v :)  -- ベースケース: 文字列が空なら自分自身(v)を追加
      solve v (c:cs) =
        case c of
          -- 'L': 再帰(v+1) -> 自分(v) の順
          -- Haskellの (.) は数学の合成関数 (f . g) x = f (g x) なので、
          -- 左側が「先頭に近い方」になります。
          'L' -> solve (v + 1) cs . (v :)
          
          -- 'R': 自分(v) -> 再帰(v+1) の順
          'R' -> (v :) . solve (v + 1) cs

  -- 0 からスタートし、最後に空リスト [] を適用して実体化
  let ans = solve 0 s []

  printList ans
