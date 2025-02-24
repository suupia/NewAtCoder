main :: IO ()
main = do
  s <- getLine
  putStrLn $ filter (== '2') s
