main :: IO ()
main = (readLn :: IO Int) >>= (\n -> print(n-1))
