{-# LANGUAGE CPP #-}
import Control.Monad
import Data.Array
import Data.List
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import qualified Data.Set as S
import Data.Maybe (fromMaybe)

-- 入力系
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine


-- ダイクストラ法: 頂点は 1..n
dijkstra :: Int -> Int -> Array Int [(Int, Int)] -> Int
dijkstra n start graph = go (S.singleton (0, start)) (listArray (1,n) (repeat maxBound) // [(start,0)])
  where
    go :: S.Set (Int, Int) -> Array Int Int -> Int
    go q dist
      | S.null q  = dist ! n
      | u == n    = du
      | otherwise = go q'' dist''
      where
        ((du,u), q') = S.deleteFindMin q
        -- uからの遷移を確認
        (dist'', q'') = foldl' relax (dist, q') (graph ! u)
        relax (darr, pq) (v, w) =
          let alt = du + w
          in if alt < darr ! v
             then (darr // [(v, alt)], S.insert (alt, v) pq)
             else (darr, pq)

-- メイン処理
main :: IO ()
main = do
  [n] <- getInts
  absx <- replicateM (n-1) getInts
  -- absx :: [[Int]] 各行は [A, B, X]
  let info = concat [ [(i, (i+1, a)), (i, (x, b))] | (i, [a,b,x]) <- zip [1..] absx ]
      graph = accumArray (flip (:)) [] (1,n) info
  print $ dijkstra n 1 graph
