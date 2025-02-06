main = do
  [x, y] <- map read . words <$> getLine
  print (y - x + 1)
