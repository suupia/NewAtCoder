main :: IO ()
main = do
  s <- getLine
  let n = length s
      sRev = reverse s
      idx = head [i | i <- [0..n], take (n - i) (drop i s) == take (n - i) sRev]
      suffixToAdd = take idx sRev
  putStrLn $ s ++ suffixToAdd
