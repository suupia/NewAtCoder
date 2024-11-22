main = getLine >>= (\ [a, b] -> print $ max a b) . map (read::String -> Int) . words
-- main = getLine >>= (\ [a, b] -> print $ a + b) . map read . words