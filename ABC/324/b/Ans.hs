main :: IO ()
main = do
  line <- getLine
  let n = read line :: Int
  let found = or [2^x * 3^y == n | x <- [0..99], y <- [0..99]]
  putStrLn $ if found then "Yes" else "No"
