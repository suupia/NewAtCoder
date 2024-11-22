toDay d 
    | d < 1 = "."
    | d > 31 = " "
    | otherwise = show d

main = do
    let weeks = [map (+7*b) a | let a = [-2..4], b<-[0..5]]
    let mounth = [map toDay a | a<-weeks]
    mapM_ printList mounth
        where printList = putStrLn . unwords

