import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Set qualified as Set

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

step :: Set.Set Int -> Int -> Set.Set Int
step appeared a = Set.insert a appeared

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let sumLInfo = scanl step Set.empty as
  let sumRInfo = reverse $ scanl step Set.empty (reverse as)
  let sumL = map Set.size sumLInfo
  let sumR = map Set.size sumRInfo
  print $ maximum $ zipWith (+) sumL sumR

