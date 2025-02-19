inf :: Integer
inf = 2 * (10 :: Integer) ^ (18 :: Integer)

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine

  let step :: Integer
           -> ((Integer, Bool) -> (Integer, Bool))
           -> (Integer, Bool)
           -> (Integer, Bool)
      step i next (ans, done)
        | done      = (ans, done)    -- すでに break 済みなら以降はスルー
        | otherwise =
            let x    = (m + i - 1) `div` i  -- ceil(m/i)
                ans' = if x <= n 
                       then min ans (i * x)
                       else ans
            in
              if i > x
                 then (ans', True)          -- break 相当（以降 next を呼ばない）
                 else next (ans', False)    -- 次の要素へ

      -- foldr は「右」から畳み込んでいきますが、
      -- 実行順序的には先頭要素(1)から順に step を呼びます。
      -- （Haskell の遅延評価下で、必要な分だけ再帰的に展開）
      (result, _) = foldr step id [1 .. n] (inf, False)

  if result == inf
    then print (-1 :: Int)
    else print result
