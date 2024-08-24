import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import Data.List (nub)
import Language.Haskell.TH (prim)

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words

getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

main = do
    n <- getInt
    s <- getLine
    let list = f s (0,0)
    let sortedList = sort list
    putStrLn $ result $ g sortedList

data Direction = L | R | U | D

f :: [Char] -> (Int, Int) -> [(Int, Int)]
f [] val = [val]
f (s:ss) val | s == 'L' = val : f (ss) (fst val - 1, snd val)
             | s == 'R' = val : f (ss) (fst val + 1, snd val)
             | s == 'U' = val : f (ss) (fst val , snd val + 1)
             | s == 'D' = val : f (ss) (fst val, snd val - 1)

g [] = False
g [x] = False
g (x:y:xs) = if x == y
             then True
             else g (y:xs)

result flag = if flag
            then "Yes"
            else "No"

ex1 = "RLURU"
ex2 = "URDDLLUUURRRDDDDLLLL"


-- hasDuplicates :: [(Int, Int)] -> Bool
-- hasDuplicates xs = length xs /= length (nub xs)
