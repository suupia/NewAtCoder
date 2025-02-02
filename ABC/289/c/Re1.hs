import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Data.Set qualified as Set
import Data.Bits

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

-- ビット探索で選択された集合の要素をまとめ、n個全てが含まれるか判定
isValidCombination :: Int -> [[Int]] -> Int -> Bool
isValidCombination n infos bitMask = (== n) . Set.size . Set.fromList $ concat [infos !! i | i <- [0 .. length infos - 1], testBit bitMask i]

main :: IO ()
main = do
  [n, m] <- getInts
  infos <- replicateM m $ do
    c <- getInt
    getInts

  -- 全ての組み合わせをビット探索
  let totalCombinations = 1 `shiftL` m  -- 2^m 通り
      validCombinations = filter (isValidCombination n infos) [0 .. totalCombinations - 1]

  print $ length validCombinations

