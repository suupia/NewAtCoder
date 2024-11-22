import Data.Char

main :: IO ()
main = do
    n <- readLn :: IO Int
    s <- getLine
    let classify c
              | isUpper c = "uppercase"
              | isLower c = "lowercase"
              | isDigit c = "digit"
              | otherwise = [c]
    mapM_ (putStrLn . classify) s