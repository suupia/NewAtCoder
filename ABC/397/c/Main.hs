import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

step :: (Int, UArray Int Int) -> Int -> (Int, UArray Int Int)
step (typeCount, counter') a
  | counter' ! a == 0 = (typeCount + 1, counter' // [(a, 1)])
  | otherwise         = (typeCount, counter')

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let initCounter = listArray (1, n) (repeat 0) :: UArray Int Int
  let sumLInfo = scanl step (0, initCounter) as
  let sumRInfo = reverse $ scanl step (0, initCounter) (reverse as)
  let sumL = map fst sumLInfo
  let sumR = map fst sumRInfo
  print $ maximum $ zipWith (+) sumL sumR
