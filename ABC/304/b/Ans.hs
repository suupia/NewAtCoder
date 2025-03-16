main :: IO ()
main = do
  s <- getLine
  let n = length s
  putStrLn $ take n (take 3 s ++ repeat '0')

