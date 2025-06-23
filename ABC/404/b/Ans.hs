import Control.Monad (replicateM)
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, m] <- getInts
  cs <- getInts
  animalZoos <- replicateM m $ do
    (k:rest) <- getInts
    return rest

  let zooCombinations = replicateM n [0,1,2]
      isValid visits =
        all (\zoos -> sum [visits !! (zoo - 1) | zoo <- zoos] >= 2) animalZoos
      totalCost visits =
        sum [visits !! i * cs !! i | i <- [0..n-1]]
      validCosts = [totalCost visits | visits <- zooCombinations, isValid visits]

  print (minimum validCosts)
