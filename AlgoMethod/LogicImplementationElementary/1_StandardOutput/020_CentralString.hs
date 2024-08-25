main = do
    s <- getLine
    putChar $ s !! (length s `div` 2)
