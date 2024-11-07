day n = case n of
    0 -> "Sun"
    1 -> "Mon"
    2 -> "Tue"
    3 -> "Wed"
    4 -> "Thu"
    5 -> "Fri"
    6 -> "Sat"
    _ -> error "invalid input"

main = do
    d <- readLn :: IO Int
    let start = 5
    let ans = (d-1) + start
    putStrLn $ day $ ans `mod` 7