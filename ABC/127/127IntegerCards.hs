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
    [n,m] <- getIntList
    as <- getIntList
    list <- replicateM m getIntList
    print $ sum $ result as list

result as list = replaceRe (sort as) (toNewList list)

replaceRe [] newList = []
replaceRe as [] = as
replaceRe (a:as) newList = if a < head newList
                           then head newList : replaceRe as (tail newList)
                           else a : replaceRe as newList

toNewList :: [[Int]] -> [Int]
toNewList list = repeatList bs cs
    where sortedList = sortBy (\xs ys-> compare (ys!!1) (xs!!1)) list -- 降順にしていることに注意
          bs = concat $ map (take 1) sortedList
          cs = concat $ map (drop 1) sortedList


repeatList [] [] = []
repeatList [] cs = cs
repeatList bs [] = bs
repeatList (b:bs) (c:cs) = (take b $ repeat c) ++ repeatList bs cs




-- recFunc :: [Int] -> [[Int]] -> [Int]
-- recFunc as [] = as
-- recFunc as list = recFunc nextList (tail list)
--     where nextList = replace ( head list !! 0) (head list !! 1) $ sort as


-- func as list = replace ( list !! 0 !! 0) (list !!0 !! 1) $ sort as

-- replace _ _ [] = []
-- replace 0 _ as = as
-- replace b c (a:as)= if a < c
--                      then c : replace (b-1) c as
--                      else a : replace b c as
