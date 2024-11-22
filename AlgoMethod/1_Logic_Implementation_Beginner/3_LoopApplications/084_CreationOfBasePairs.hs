basePair c = case c of
    'A' -> 'T'
    'T' -> 'A'
    'C' -> 'G'
    'G' -> 'C'

main = do
    n <- readLn :: IO Int
    s <- getLine
    putStrLn $ map basePair s