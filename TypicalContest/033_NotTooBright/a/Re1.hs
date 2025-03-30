main :: IO ()
main = do
  [h, w] <- map read . words <$> getLine
  let ans = (h * w + 1) `div` 2
  print ans
