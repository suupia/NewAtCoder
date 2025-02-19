inf :: Integer
inf = 2 * (10 :: Integer) ^ (18 :: Integer)

main :: IO ()
main = do
  [n, m] <- map read . words <$> getLine
      -- 再帰的に i を 1 から n まで動かし、
      -- 条件を満たせば ans を更新、i > x ならループを抜ける（終了）
  let loop :: Integer -> Integer -> Integer
      loop i ans
        | i > n        = ans                  -- i が n を超えたら終了
        | otherwise    =
            let x = (m + i - 1) `div` i       -- (m + i - 1) / i の切り捨て (ceil 相当)
                ans' = if x <= n 
                       then min ans (i * x)   -- x <= n なら最小値を更新
                       else ans
            in  if i > x 
                then ans'                     -- i > x ならそこで「break」
                else loop (i + 1) ans'        -- そうでなければ次へ

    -- ループ開始
  let result = loop 1 inf

  if result == inf
    then print (-1 :: Int)
    else print result
