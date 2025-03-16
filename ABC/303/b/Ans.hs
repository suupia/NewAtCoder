import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts
  photos <- replicateM m getInts

  let initMatrix = listArray ((1,1), (n,n)) (repeat False) :: UArray (Int, Int) Bool
  let finalMatrix = foldl' (\acc row ->
        let pairs = zip row (tail row)  -- ex: [1,2,3,4] -> [(1,2),(2,3),(3,4)]
            updates = [((min a b, max a b), True) | (a,b) <- pairs]
        in acc // updates
        ) initMatrix photos

  let goodCount = length . filter id . elems $ finalMatrix
      allCount = n*(n-1) `div` 2
      discordCount = allCount - goodCount

  print discordCount

