main = do
    n <- readLn :: IO Int
    s <- getLine
    t <- getLine
    let ans = f s t
    print ans

f :: String -> String -> Int
f [] [] = 0
f (s:ss) (t:tt) = (if s /= t then 1 else 0) + f ss tt
f _ _ = 0  -- 長さが異なる場合、余った文字は無視
