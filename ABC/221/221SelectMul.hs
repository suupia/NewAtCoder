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
    nString <- getLine
    let intList = map (\x -> read [x] :: Int) nString
    let sortedList = reverse $ sort intList
    print $ result sortedList

result :: [Int] -> Int
result sortedList = multiple ( (toPairs $ evenElements sortedList) (oddElements sortedList) ) (isOddNum sortedList)

toPairs evenList oddList = if length evenList > length oddList
                         then func $ zip evenList (oddList++[0])
                         else func $ zip evenList oddList

listToInt :: [Int] -> Int
listToInt list = foldl (\x y -> x * 10 + y) 0 list

isOddNum list =  isOdd $ length list
    where isOdd n = n `mod` 2 == 1

evenElements :: [Int] -> [Int]
evenElements [] = []
evenElements [x] = [x]
evenElements (x:y:xs) = x : evenElements xs

oddElements :: [Int] -> [Int]
oddElements [] = []
oddElements [x] = []
oddElements (x:y:xs) = y : oddElements xs

fstElements :: [(Int,Int)] -> [Int]
fstElements xs = map fst xs

sndElements :: [(Int,Int)] -> [Int]
sndElements xs = map snd xs

multiple :: [(Int,Int)] -> Bool -> Int
multiple xs isOdd = if isOdd
                    then result `div` 10
                    else result
   where result =   (listToInt $ map fst xs ) * (listToInt $ map snd xs)


func :: [(Int,Int)] -> [(Int,Int)]
func [] = []
func (x:xs) = if fst x /= snd x
                   then (snd x, fst x) : xs
                   else x: func xs
