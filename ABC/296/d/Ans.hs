inf :: Integer
inf = 2 * (10 :: Integer) ^ (18 :: Integer)

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine

  let step :: Integer -> (Integer, Bool) -> (Integer, Bool)
      step i (ans, done)
        | done      = (ans, done)
        | otherwise =
            let x    = (m + i - 1) `div` i  -- ceil(m/i)
                ans' = if x <= n 
                       then min ans (i * x)
                       else ans
            in
              if i > x
                 then (ans', True)
                 else (ans', False)

      (result, _) = foldr step (inf, False) [1 .. n]

  if result == inf
    then print (-1 :: Int)
    else print result
