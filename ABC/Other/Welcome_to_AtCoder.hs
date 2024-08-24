import Control.Applicative
main = do 
    a <- readLn :: IO Int
    [b,c] <-map read.words <$> getLine
    s <- getLine
    -- putStrLn $ unwords[show (a+ b+ c), s ]
    putStrLn $ show (a+b+c) ++ "" ++ s