import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List (unfoldr, sort)
import qualified Data.IntMap.Strict as M
import qualified Data.Set as S

main :: IO ()
main = do
  [t] <- getInts
  replicateM_ t $ do
    [n] <- getInts
    as <- getInts
    print $ solve n as

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

solve :: Int -> [Int] -> Int
solve n as =
  let posMap = buildPosMap as
      indexedPairs = zip as (tail as)
      validPairs = go indexedPairs posMap S.empty
  in S.size validPairs

-- 各値の出現位置を記録する IntMap
buildPosMap :: [Int] -> M.IntMap [Int]
buildPosMap as = M.fromListWith (++) [(a, [i]) | (i, a) <- zip [0..] as]

-- 隣接ペアを見て条件を満たすものを Set に追加
go :: [(Int, Int)] -> M.IntMap [Int] -> S.Set (Int, Int) -> S.Set (Int, Int)
go [] _ s = s
go ((a, b):ps) posMap s
  | a == b = go ps posMap s
  | (min a b, max a b) `S.member` s = go ps posMap s
  | otherwise = case (M.lookup a posMap, M.lookup b posMap) of
      (Just [a1, a2], Just [b1, b2]) ->
        let adjacentA = abs (a1 - a2) == 1
            adjacentB = abs (b1 - b2) == 1
        in if adjacentA || adjacentB
             then go ps posMap s
             else
               let v = sort [a1, a2, b1, b2]
               in if v !! 0 + 1 == v !! 1 && v !! 2 + 1 == v !! 3
                    then go ps posMap (S.insert (min a b, max a b) s)
                    else go ps posMap s
      _ -> go ps posMap s
