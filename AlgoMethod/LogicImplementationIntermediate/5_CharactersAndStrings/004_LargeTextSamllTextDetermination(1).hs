import Data.Char
main = do
    c <- getChar
    putStrLn $ if isUpper c then "uppercase" else "lowercase"