
import Control.Monad
import Data.Char

main = do
    [n,k] <- map read . words <$> getLine
    s <-  getLine
    putStrLn $ toLowerK k s


toLowerK k list = frist ++ middle ++ last
 where frist = take (k-1) list
       middle = ( toLower $ head $ reverse $ take k list ): []
       last = drop k list

-- getLine return IO String
-- use puStrLn to print String without ""
