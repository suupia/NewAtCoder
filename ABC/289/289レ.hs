import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import Language.Haskell.TH (prim)

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words

getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

main = do
    [n,m] <- getIntList
    -- nString <- getLine
    -- let as = map (\x -> read [x] :: Int) nString
    as <- getIntList
    putStrLn $ unwords $ map show $ result as n


result :: [Int] -> Int -> [Int]
result as n = if as /= []
              then final
              else [1..n]
    where diffList = func as n
          tmp = recTake diffList [1..n]
          dialList = omitEmpty tmp
          final = mconcat $ map reverse dialList

omitEmpty [] = []
omitEmpty (x:xs) = if x == []
                   then omitEmpty xs
                   else x : omitEmpty xs

recTake :: [Int] -> [Int] -> [[Int]]
recTake [] as = [as]
recTake (x:xs) as = take x as : recTake xs (drop x as)

func :: [Int] -> Int -> [Int]
func as count = diff list count
    where list = recFunc as 0

diff :: [Int] -> Int -> [Int]
diff list length = map (\pair -> fst pair - snd pair) pairList
   where pairList = zip (list++[length]) (0:list)

recFunc :: [Int] -> Int -> [Int]
recFunc [] i  = [i+1]
recFunc (a:as) i  = if a == i+1
                    then  recFunc as (i+1)
                    else  (i+1) :recFunc (a:as) (i+1)
