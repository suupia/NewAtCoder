import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
 
readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words
getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

main = do
    getInt
    list <- getIntList
    print $ result list

result list = snd $  (sort $ zip list [1..])  !! (length list - 2)

func list = sort $ zip list [1..]