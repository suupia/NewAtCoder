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
    [r, d, a] <- getIntList
    mapM_  print $ result r d a 10

-- a = 3 : (map (+4) a)

recurrenceList a0 f = ak
  where ak = a0 : (map f ak)

recurrence r d ak = r * ak - d

result r d a n = tail $ take (n + 1) $ recurrenceList a (recurrence r d)
