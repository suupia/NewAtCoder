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
    str <- getLine
    putStrLn $ result str

result :: String -> String
result str = map func str
    where func n = if n == '0'
                   then '1'
                   else '0'
