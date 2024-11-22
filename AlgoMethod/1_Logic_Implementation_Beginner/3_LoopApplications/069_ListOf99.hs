
kuku m n = show m ++ " * " ++ show n ++ " = " ++ show (m * n)
main = do
    mapM_ putStrLn [kuku m n | m <- [1..9], n <- [1..9]]