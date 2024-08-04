import Control.Monad

main = do
    a <- read <$> getLine :: IO Int
    getLine
    getLine
    getLine
    e <-  read <$> getLine :: IO Int
    k <-  read <$> getLine :: IO Int
    putStrLn $ result a e k


result a e k = if e - a > k
                then  ":("
                else "Yay!"
