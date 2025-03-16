main :: IO ()
main = do
  x <- readLn 
  print $ case () of
    _ | x >= 38.0   -> 1
      | x >= 37.5   -> 2
      | otherwise   -> 3
