import Control.Monad (replicateM)
import Data.Array
import Data.List (minimumBy)
import Data.Ord (comparing)

main :: IO ()
main = do
    [n, m] <- fmap (map read . words) getLine
    costs <- fmap (listArray (1, n) . map read . words) getLine
    animalZoos <- replicateM m $ do
        xs <- fmap (map read . words) getLine
        let (_:rest) = xs
        return rest

    let maxVisits = 10  -- upper limit, you can adjust if needed
    let zooCombinations = replicateM n [0..maxVisits]

    let isValid visits =
          all (\zoos -> sum [visits !! (zoo - 1) | zoo <- zoos] >= 2) animalZoos

    let totalCost visits =
          sum [visits !! (i - 1) * costs ! i | i <- [1..n]]

    let validCosts = [totalCost visits | visits <- zooCombinations, isValid visits]

    print $ minimum validCosts
