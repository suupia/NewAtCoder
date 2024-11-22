main = mapM_ (putStrLn . f) [1 .. 9]
  where
    f n = concatMap show (replicate n n)