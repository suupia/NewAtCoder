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
    getInt
    as <- getIntList
    x <- getInt
    print $ result x as

result x as = divResult x as + remainResult x as

divResult x as =  x `div` sum as *  length as

remainResult x as = recursion (x - (x `div` sum as) * sum as) (cycle as) 0 0


func x as = recursion x (cycle as) 0 0

recursion x [] sum i = i
recursion x (a:as) sum i = if x < sum
                      then i
                      else recursion x as (sum+a) (i+1)
