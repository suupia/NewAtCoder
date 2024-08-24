import Control.Monad
import Data.Char
import Data.Map.Internal.Debug (ordered)

main = do
    str <- getLine ::IO String
    let list =  map digitToInt  str
    putStrLn $ result list

result list = if order list && same list 
              then "Strong"
              else "Weak"

order [x] = False
order (x:y:xs) | x == 9 = if y == 0 then order (y:xs) else True
                | otherwise = if y == x+1 then order (y:xs) else True

same [x] = False
same (x:y:xs) = if x == y 
                then same (y:xs) 
                else True