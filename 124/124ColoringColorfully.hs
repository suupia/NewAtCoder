import Control.Monad
import Data.Char

main = do
    str <- getLine ::IO String
    let list =  map digitToInt  str
    print $ result2 list

result2 (x:xs) = if x == 0
               then countNotSame $ zip (x:xs) (cycle [0,1])
               else countNotSame $ zip (x:xs) (cycle [1,0])
countNotSame list = length $ filter (\x -> (fst x) /= (snd x) ) list
