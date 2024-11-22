main = do
  n <- readLn :: IO Int
  let s = map
          ( \n ->
              case (n `mod` 3, n `mod` 5) of
                (0, 0) -> "FizzBuzz"
                (0, _) -> "Fizz"
                (_, 0) -> "Buzz"
                _ -> show n
          )
          [1 .. n]
  print $ length $ filter (== "Fizz") s