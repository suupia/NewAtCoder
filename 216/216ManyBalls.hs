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
    n <- getInt
    putStrLn $ reverse $ func n

func :: Int -> [Char]
func 0 = []
func n | isEven n = 'B' :func (n `div` 2)
         | otherwise = 'A' :func (n-1)

isEven n = if n `mod` 2 == 0
           then True
           else False
