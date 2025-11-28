main :: IO ()
main = do
  _ <- getLine -- Nは使わないので読み捨てる（getLineだけでOK）
  s <- getLine
  
  let tc = length $ filter (== 'T') s
  let ac = length $ filter (== 'A') s
  
  -- 1. 勝数が多い方が勝ち
  -- 2. 同点なら、最後の文字（追いついた人）の「逆」が勝ち
  let winner
        | tc > ac   = "T"
        | ac > tc   = "A"
        | otherwise = if last s == 'A' then "T" else "A"
        
  putStrLn winner
