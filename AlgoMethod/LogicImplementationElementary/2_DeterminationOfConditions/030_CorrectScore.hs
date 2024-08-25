main = readLn >>= \n -> putStrLn $ if 0 <= n && n <= 100 then "valid" else "invalid"
