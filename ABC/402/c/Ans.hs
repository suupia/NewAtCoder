import           Control.Monad
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char             (isSpace)
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getMaxIndex :: UArray Int Int -> [Int] -> Int
getMaxIndex indexList = foldl' (\acc a -> max acc (indexList ! a)) 0

main :: IO ()
main = do
  [n, m] <- getInts
  infos <- replicateM m getInts
  bs <- getInts
  let indexList =
        let sorted = sort $ zip bs [0 ..]
         in listArray (0, length bs - 1) (map snd sorted)
      counts =
        let maxIndices = map (getMaxIndex indexList . map (subtract 1) . tail) infos
         in accumArray (+) 0 (0, n - 1) (map (,1) maxIndices) :: UArray Int Int
  mapM_ print $ tail $ scanl (+) 0 (elems counts)
