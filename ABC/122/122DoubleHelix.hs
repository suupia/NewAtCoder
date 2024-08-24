import Control.Monad

main = do
    b <- getLine
    putStrLn $ result b


result b | b == "A" = "T"
         | b == "T" = "A"
         | b == "G" = "C"
         | b == "C" = "G"
