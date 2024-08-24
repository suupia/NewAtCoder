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
    list <- replicateM m getIntList
    print $ result list
    -- print "--------"
    -- print  $ map sort list

result list = func4 0 $ func3 $ func2 $ map sort list


-- func ans [[]] = ans
-- func ans [[x,y]] = ans
-- func ans ([x,y]:[a,b]:xs) = if y == b
--                             then func (ans + 1 ) ([a,b]:xs)
--                             else func ans ([a,b]:xs)

func2 list = map (\x -> head x) list

func3 list = sort list

func4 ans [] = ans
func4 ans [x] = ans
func4 ans (x:y:xs) = if x == y
                     then func4 (ans +1 ) (y:xs)
                     else func4 ans (y:xs)
