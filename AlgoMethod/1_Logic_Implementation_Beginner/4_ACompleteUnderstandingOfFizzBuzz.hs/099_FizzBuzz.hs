main = do
  n <- readLn :: IO Int
  mapM_
    ( putStrLn . \n ->
        case (n `mod` 3, n `mod` 5) of
          (0, 0) -> "FizzBuzz"
          (0, _) -> "Fizz"
          (_, 0) -> "Buzz"
          _ -> show n
    )
    [1 .. n]