import Control.Monad

main = do
    a <- read <$> getLine
    b <- read <$> getLine
    print $ a + b