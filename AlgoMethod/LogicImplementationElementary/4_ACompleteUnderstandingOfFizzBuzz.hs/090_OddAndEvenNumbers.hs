main = getLine >>= putStrLn . (\x -> if even x then "even" else "odd") . (read :: String -> Int)
