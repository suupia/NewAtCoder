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
    n <- getInt
    xs <- map read . words <$> getLine
    let sortList = sort xs
    let list = tailDrop n $ headDrop n $ sortList
    let ans = average list
    print $ average list
headDrop n xs = drop n xs

tailDrop n xs = reverse $ drop n $ reverse xs

average :: Fractional a => [a] -> a
average xs = sum xs / fromIntegral (length xs)
