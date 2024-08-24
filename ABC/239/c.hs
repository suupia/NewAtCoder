import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import qualified Data.Set as Set -- for ordNub

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words
getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

ordNub :: (Ord a) => [a] -> [a]
ordNub l = go Set.empty l
  where
    go _ [] = []
    go s (x:xs) = if x `Set.member` s then go s xs
                                      else x : go (Set.insert x s) xs

-- template

main = do
    [x1, y1, x2, y2] <- getIntList
    let rangeX = [-2..2]
        rangeY = [-2..2]
        points = [(x, y) | x <- rangeX, y <- rangeY]
    putStrLn $ if solve x1 y1 x2 y2 points then "Yes" else "No"
    
solve :: Int -> Int -> Int -> Int -> [(Int, Int)] -> Bool
solve x1 y1 x2 y2 = any (\(x, y) -> distance2 (x1, y1) (x1+x, y1+y) == 5 && distance2 (x2, y2) (x1+x, y1+y) == 5)


distance2 :: Num a => (a, a) -> (a, a) -> a
distance2 (x1, y1) (x2, y2) = (x1 - x2) ^ 2 + (y1 - y2) ^ 2

