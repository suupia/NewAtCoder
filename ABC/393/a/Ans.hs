main :: IO ()
main = do
  [s1,s2] <- words <$> getLine
  let ans :: Int 
        | s1 == "sick" && s2 == "sick" = 1
        | s1 == "sick" && s2 == "fine" = 2
        | s1 == "fine" && s2 == "sick" = 3
        | otherwise = 4
  print ans  
