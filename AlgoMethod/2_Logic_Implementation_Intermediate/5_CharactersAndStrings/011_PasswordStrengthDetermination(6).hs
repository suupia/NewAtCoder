import Control.Monad (when)
import Data.Char (isLower, isUpper, isDigit)
import System.Exit (exitSuccess)

main :: IO ()
main = do
    password <- getLine
    when (length password < 6 || 64 < length password) $ do 
        putStrLn "invalid"
        exitSuccess

    let point = length $ filter id [f1 password, f2 password, f3 password, f4 password, f5 password] 
          where 
            f1 s = 10 <= length s 
            f2 = any isLower
            f3 = any isUpper
            f4 = any isDigit 
            f5 = any (`elem` "!?@")
    let ans 
          | point <= 2 = "weak"
          | point == 3 = "medium"
          | point >= 4 = "strong"
    putStrLn ans
  
