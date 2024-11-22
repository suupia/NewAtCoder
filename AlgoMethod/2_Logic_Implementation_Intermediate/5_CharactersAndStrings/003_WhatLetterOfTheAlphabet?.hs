import Data.Char
main = do
    s <- getChar
    print $ ord s - ord 'a' + 1