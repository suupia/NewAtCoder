main = do
  [a, b] <- map read . words <$> getLine
  [x, y] <- map read . words <$> getLine
  putStrLn $ if isPass a b x y then "Yes" else "No"
  where
    isPass a b x y
      | a < x = False
      | a + b >= y = True
      | otherwise = False