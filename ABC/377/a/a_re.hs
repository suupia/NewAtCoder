import Data.List
main = getLine >>= putStrLn . (\s -> if sort s == "ABC" then "Yes" else "No")
