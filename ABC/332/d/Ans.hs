import Control.Monad (replicateM)
import Data.List (permutations)
import Data.Maybe (fromJust)
import qualified Data.ByteString.Char8 as BS

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

type Grid = [[Int]]

-- グリッドを順列P, Qでシャッフル
permuteGrid :: [Int] -> [Int] -> Grid -> Grid
permuteGrid p q grid = [[grid !! i !! j | j <- q] | i <- p]

-- 転倒数を数える（隣接swapのみでソートする手数）
inversionCount :: [Int] -> Int
inversionCount xs = length [(i, j) | i <- [0..length xs - 1], j <- [i+1..length xs - 1], xs !! i > xs !! j]

main :: IO ()
main = do
  [h, w] <- getInts
  a <- replicateM h getInts
  b <- replicateM h getInts

  let ps = permutations [0..h-1]
      qs = permutations [0..w-1]

      validMoves = [inversionCount p + inversionCount q |
        p <- ps, q <- qs,
        permuteGrid p q a == b
        ]

  if null validMoves
    then print (-1)
    else print (minimum validMoves)
