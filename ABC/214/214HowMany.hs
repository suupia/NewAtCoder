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
    [s,t] <- getIntList
    print $ result s t

result s t =  length [(a, b, c) | a <- [0 .. s], b <- [0 .. s], c <- [0 .. s], a + b + c <= s, a * b * c <= t]

-- result' s t =  length [(a, b, c) | a <- [0 .. s], b <- [0 .. s], c <- [0 .. s], (a + b + c <= s && a * b * c <= t)]
