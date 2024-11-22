main = do
    n <- readLn :: IO Int
    let xs = [0..n-1]        -- 山Aの上からN枚
    let ys = [2*n-1,2*n-2..n]  -- 山Aの下からN枚
    let ans = concat $ zipWith (\x y -> [x,y]) xs ys
    mapM_ print ans