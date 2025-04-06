import qualified Data.ByteString.Char8 as BS
import qualified Data.IntMap.Strict    as M
import           Data.List             (unfoldr)
import qualified Data.Vector.Unboxed   as VU

-- 与えられた配列から、種類数が高々 k の部分列のうち最大の長さを求める
solve :: Int -> Int -> [Int] -> Int
solve n maxK as = go 0 0 M.empty 0 0
  where
    a = VU.fromListN n as
    go :: Int -> Int -> M.IntMap Int -> Int -> Int -> Int
    go l r freqMap best curK
      | r == n = best -- when right reaches the end, return the best length
      | M.member nextVal freqMap = go l (r + 1) updatedFreqMap newBest curK -- expand right and same curK 
      | (maxK - curK) > 0 = go l (r + 1) updatedFreqMap newBest (curK + 1) -- expand right and increase curK
      | freqMap M.! (a VU.! l) > 1 = go (l + 1) r reducedFreqMap best curK -- shrink left and same curK
      | otherwise = go (l + 1) r reducedFreqMap best (curK - 1) -- shrink left and decrease curK
      where
        nextVal = a VU.! r
        updatedFreqMap = M.insertWith (+) nextVal 1 freqMap
        reducedFreqMap = M.update (\x -> if x > 1 then Just (x - 1) else Nothing) (a VU.! l) freqMap
        newBest = max best (r + 1 - l)

readInts :: IO [Int]
readInts = unfoldr (BS.readInt . BS.dropWhile (== ' ')) <$> BS.getLine

main :: IO ()
main = do
  [n, k] <- readInts
  a <- readInts
  print $ solve n k a
