{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Set qualified as Set

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


main :: IO ()
main = do
  -- 入力の取得
  [n, t, m] <- getInts
  bads <- replicateM m $ do
    [a, b] <- getInts
    return (a - 1, b - 1) -- 0-indexedに変換

  -- 不正な組み合わせをセットに格納
  let badSet = Set.fromList bads

  -- チーム分けの全パターンを生成し、条件を満たすものをカウント
  let allTeams = generateTeams n t
  let validTeams = filter (isValidTeam badSet) allTeams
  print (length validTeams)

-- チーム分けの全パターンを生成する関数
generateTeams :: Int -> Int -> [[Int]]
generateTeams n t = map (map (+1)) (splitIntoTeams [0..n-1] t)

-- リストをt個の部分リストに分割する関数
splitIntoTeams :: [Int] -> Int -> [[Int]]
splitIntoTeams [] _ = []
splitIntoTeams xs t = let (team, rest) = splitAt (length xs `div` t) xs
                       in team : splitIntoTeams rest t

-- チームが条件を満たすかを判定する関数
isValidTeam :: Set.Set (Int, Int) -> [Int] -> Bool
isValidTeam badSet team = all (\(a, b) -> not (Set.member (a, b) badSet || Set.member (b, a) badSet)) pairs
  where
    pairs = [(a, b) | a <- team, b <- team, a < b]
