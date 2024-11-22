import Control.Monad

main = do
    s <- getLine :: IO String
    putChar $ head s