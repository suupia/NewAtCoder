
main = do
    s <- getLine :: IO String
    let list = zip s [1..]
    print $ f list

camel = ['A'..'Z']


f :: Num a => [(Char, a)] -> a
f [] = 0
f (s:ss) = if (fst s) `elem` camel
         then snd s
         else f ss
