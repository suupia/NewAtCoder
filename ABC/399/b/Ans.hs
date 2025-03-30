{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Char             (isSpace)
import           Data.List             (sortOn, unfoldr)
import           Data.Ord              (Down (..))

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- 同点に対して同じランクをつけるランキングを生成
assignRanks :: [((Int, Int), Int)] -> [(Int, Int)]
assignRanks = go 0 0
  where
    go _ _ [] = []
    go prevScore prevRank (((score, idx), rank) : rest)
      | score == prevScore = (idx, prevRank) : go score prevRank rest
      | otherwise = (idx, rank) : go score rank rest

main :: IO ()
main = do
  [n] <- getInts
  scores <- getInts
  let indexedScores = zip scores [1 ..]
      sortedByScore = sortOn (Down . fst) indexedScores
      withRank = zip sortedByScore [1 ..]
      ranked = assignRanks withRank
      finalResult = sortOn fst ranked
  mapM_ (print . snd) finalResult
