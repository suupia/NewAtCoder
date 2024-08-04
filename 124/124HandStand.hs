import Control.Monad
import Data.Char

-- main = do
--     [n,k] <- map read . words <$> getLine
--     str <- getLine ::IO String
--     let list =  map digitToInt  str
--     print $

func [] k = [k]
func (x:[])  k = k: []
func (x:y:xs) k = if x == y
                     then func (y:xs) (k+1)
                     else k : func (y:xs) 1

toTmp list = func list 1
