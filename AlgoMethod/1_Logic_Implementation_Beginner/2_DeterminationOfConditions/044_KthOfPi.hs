main = do
    let pi = [3,1,4,1,5,9,2,6,5,3]
    k <- readLn :: IO Int
    print $ pi !! k 