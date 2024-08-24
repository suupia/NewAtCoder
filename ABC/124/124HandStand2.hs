import Control.Monad
import Data.Char

-- main = do
--     [n,k] <- map read . words <$> getLine
--     str <- getLine ::IO String
--     let list =  map digitToInt  str
--     print $

runLength []  char k = [(char, k)]
runLength (x:[]) char k = (char,k): []
runLength (x:y:xs) char k = if x == y
                     then runLength (y:xs) char (k+1)
                     else (char,k) : runLength (y:xs) y 1

toRunLength list = runLength list (head list) 1


measuringMethod pairList l r rst = 