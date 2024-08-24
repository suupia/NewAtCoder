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
    getIntList
    as <- getIntList
    bs <- getIntList
    print $ minimum $ result as bs 



result as bs = func (sort as) (sort bs) []


-- func (a:as) (b:bs) ans | a == b = 0
--                        | a > b = func (a:as) bs (min ans (abs (a-b)) )
--                        | otherwise =func as (b:bs) (min ans (abs (a-b)) )  --なぜか４つ通らないものがあった
-- func _ _ ans = ans

func :: [Int] -> [Int] -> [Int]->[Int]
func (a:as) (b:bs) ans | a == b = [0]
                       | a > b = func (a:as) bs ( abs (a-b) : ans)
                       | otherwise =func as (b:bs) ( abs (a-b) : ans )
func _ _ ans = ans




-- import Control.Monad
-- import qualified Data.ByteString.Char8 as BS
-- import Data.Maybe
-- import Data.Char(digitToInt)
-- import Data.List
 
-- readInt = fst . fromJust . BS.readInt
-- readIntList = map readInt . BS.words
-- getInt = readInt <$> BS.getLine
-- getIntList = readIntList <$> BS.getLine
 
 
-- diff :: [Int] -> [Int] -> [Int] -> [Int]
 
-- diff ans (a:xa) (b:xb) = if a > b
-- then diff (abs(a-b):ans) (a:xa) xb
-- else diff (abs(a-b):ans) xa (b:xb)
 
-- diff ans _ _ = ans
 
-- main = do
--     [n, m] <- getIntList
--     a <- getIntList
--     b <- getIntList
--     let aa = sort a
--     let bb = sort b
--     print $ minimum  $ diff [] aa bb